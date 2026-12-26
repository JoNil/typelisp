#!/usr/bin/env sh
set -eu

# analyze-stage0-size.sh - linked stage0 binary size and embedded stdlib report.
#
# This reports file bytes, linked section raw sizes, optional stripped/section
# delta attribution against a base binary, and compressed/expanded
# compiler-owned payload bytes.

usage() {
    cat >&2 <<'EOF'
usage: scripts/analyze-stage0-size.sh [options] <stage0-binary>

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

Batch payload reports: scripts/analyze-stage0-size.sh --payload-batch <cases.tsv> <new-output-dir>
The section report uses llvm-readobj when available, then readelf, then objdump.
It reports only the supplied binary format; Linux and Windows binaries can be
measured independently on hosts with a compatible section reader.
EOF
}

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"
. "$ROOT/scripts/lib-stage0-declarations.sh"
. "$ROOT/scripts/lib-stage0-lzss.sh"

tab=$(printf '\t')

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
    printf '\177ELFSIZE=%s\n' "$_wef_stripped_size" > "$_wef_path"
    _wef_have=$(wc -c < "$_wef_path" | tr -d ' \t\r\n')
    _wef_pad=$((_wef_total_size - _wef_have))
    head -c "$_wef_pad" /dev/zero | tr '\0' 'A' >> "$_wef_path"
}

write_pe_fixture() {
    _wpf_path=$1
    _wpf_total_size=$2
    printf 'MZPE\n' > "$_wpf_path"
    _wpf_have=$(wc -c < "$_wpf_path" | tr -d ' \t\r\n')
    _wpf_pad=$((_wpf_total_size - _wpf_have))
    head -c "$_wpf_pad" /dev/zero | tr '\0' 'P' >> "$_wpf_path"
}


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
mkdir -p "$tmp_root"
tmp_dir=$(mktemp -d "$tmp_root/tl-stage0-size.XXXXXX")
trap 'rm -rf "$tmp_dir"' EXIT HUP INT TERM

parse_llvm_readobj_sections() {
    _tool=$1
    _bin=$2
    _out=$3
    "$_tool" --sections "$_bin" | LC_ALL=C awk -v out="$_out" '
function trim(value) {
    sub(/\r$/, "", value)
    sub(/^[ \t]+/, "", value)
    sub(/[ \t]+$/, "", value)
    return value
}

function decimal(value, s, i, c, digit, n) {
    value = trim(value)
    if (value ~ /^0[xX]/) {
        s = substr(value, 3)
        n = 0
        for (i = 1; i <= length(s); i++) {
            c = substr(s, i, 1)
            if (c >= "0" && c <= "9") {
                digit = c + 0
            } else if (c >= "a" && c <= "f") {
                digit = index("abcdef", c) + 9
            } else if (c >= "A" && c <= "F") {
                digit = index("ABCDEF", c) + 9
            } else {
                digit = 0
            }
            n = (n * 16) + digit
        }
        return n
    }
    return value + 0
}

function value_after_colon(line, value) {
    value = line
    sub(/\r$/, "", value)
    sub(/^[^:]+:[ \t]*/, "", value)
    return trim(value)
}

function flush_section() {
    if (!in_section || name == "") {
        return
    }
    if (raw == "" && size != "") {
        raw = size
        if (type == "SHT_NOBITS") {
            raw = 0
        }
    }
    if (virtual == "" && size != "") {
        virtual = size
    }
    if (raw == "") {
        return
    }
    order += 1
    print order "\t" name "\t" raw "\t" (virtual == "" ? raw : virtual) >> out
}

{ sub(/\r$/, "") }

/^Format:/ {
    format = value_after_colon($0)
}

/^[ \t]*Section[ \t]*\{/ {
    name = ""
    type = ""
    raw = ""
    virtual = ""
    size = ""
    in_section = 1
    next
}

in_section && /^[ \t]*Name:/ {
    name = value_after_colon($0)
    sub(/[ \t]+\(.*$/, "", name)
    next
}

in_section && /^[ \t]*Type:/ {
    type = value_after_colon($0)
    sub(/[ \t(].*$/, "", type)
    next
}

in_section && /^[ \t]*RawDataSize:/ {
    raw = decimal(value_after_colon($0))
    next
}

in_section && /^[ \t]*VirtualSize:/ {
    virtual = decimal(value_after_colon($0))
    next
}

in_section && /^[ \t]*Size:/ {
    size = decimal(value_after_colon($0))
    next
}

in_section && /^[ \t]*\}/ {
    flush_section()
    in_section = 0
    next
}

END {
    if (format != "") {
        print format > (out ".format")
    }
}
'
}

parse_readelf_sections() {
    _tool=$1
    _bin=$2
    _out=$3
    "$_tool" -SW "$_bin" | LC_ALL=C awk -v out="$_out" '
function decimal_hex(value, s, i, c, digit, n) {
    s = value
    sub(/^0[xX]/, "", s)
    n = 0
    for (i = 1; i <= length(s); i++) {
        c = substr(s, i, 1)
        if (c >= "0" && c <= "9") {
            digit = c + 0
        } else if (c >= "a" && c <= "f") {
            digit = index("abcdef", c) + 9
        } else if (c >= "A" && c <= "F") {
            digit = index("ABCDEF", c) + 9
        } else {
            digit = 0
        }
        n = (n * 16) + digit
    }
    return n
}

{ sub(/\r$/, "") }

/^[ \t]*\[/ {
    if ($1 == "[") {
        name = $3
        type = $4
        size = decimal_hex($7)
    } else {
        name = $2
        type = $3
        size = decimal_hex($6)
    }
    if (name == "NULL" || name == "Name" || type == "Type") {
        next
    }
    order += 1
    raw = size
    if (type == "NOBITS") {
        raw = 0
    }
    print order "\t" name "\t" raw "\t" size >> out
}
'
    printf 'ELF (readelf)\n' > "$_out.format"
}

parse_objdump_sections() {
    _tool=$1
    _bin=$2
    _out=$3
    "$_tool" -h "$_bin" | LC_ALL=C awk -v out="$_out" '
function decimal_hex(value, s, i, c, digit, n) {
    s = value
    sub(/^0[xX]/, "", s)
    n = 0
    for (i = 1; i <= length(s); i++) {
        c = substr(s, i, 1)
        if (c >= "0" && c <= "9") {
            digit = c + 0
        } else if (c >= "a" && c <= "f") {
            digit = index("abcdef", c) + 9
        } else if (c >= "A" && c <= "F") {
            digit = index("ABCDEF", c) + 9
        } else {
            digit = 0
        }
        n = (n * 16) + digit
    }
    return n
}

{ sub(/\r$/, "") }

/^[ \t]*[0-9]+[ \t]+/ {
    order += 1
    size = decimal_hex($3)
    print order "\t" $2 "\t" size "\t" size >> out
}
'
    printf 'object file (objdump)\n' > "$_out.format"
}

parse_sections_with_tool() {
    _pswt_tool=$1
    _pswt_bin=$2
    _pswt_out=$3
    : > "$_pswt_out"
    rm -f "$_pswt_out.format"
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
            sed "s/^/  $_psfb_cand: /" "$_psfb_err" >&2
        fi
    done
    return 1
}

is_elf_binary() {
    _magic=$(LC_ALL=C od -An -tx1 -N4 "$1" 2>/dev/null | tr -d ' \t\r\n')
    [ "$_magic" = "7f454c46" ]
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
        chmod u+w -- "$_pmb_copy" 2>/dev/null || true
        if ! "$_pmb_strip" "$_pmb_copy" > /dev/null 2> "$_pmb_copy.strip.err"; then
            echo "stage0 size analyzer: could not strip a copy of $_pmb_in using $_pmb_strip" >&2
            if [ -s "$_pmb_copy.strip.err" ]; then
                sed 's/^/  /' "$_pmb_copy.strip.err" >&2
            fi
            return 1
        fi
        MEASURED_BINARY_PATH=$_pmb_copy
        MEASURED_STRIPPED_APPLIED=yes
    else
        MEASURED_BINARY_PATH=$_pmb_in
        MEASURED_STRIPPED_APPLIED=no
    fi
    MEASURED_BINARY_BYTES=$(wc -c < "$MEASURED_BINARY_PATH" | tr -d ' \t\r\n')
}

count_compiler_source_lines() {
    for _src_file in $COMPILER_SOURCES; do
        [ -f "$_src_file" ] && printf '%s\n' "$_src_file"
    done | LC_ALL=C awk '
        {
            f = $0
            while ((getline line < f) > 0) {
                lines++
            }
            close(f)
        }
        END { printf "%d\n", lines + 0 }
    '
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
    cat "$tmp_dir/binary.err" >&2
    exit 1
fi

format=$(cat "$sections_tsv.format" 2>/dev/null || printf 'unknown')
binary_bytes=$(wc -c < "$BINARY" | tr -d ' \t\r\n')
section_raw_total=$(LC_ALL=C awk -F '\t' '{ total += $3 } END { printf "%d\n", total }' "$sections_tsv")
section_virtual_total=$(LC_ALL=C awk -F '\t' '{ total += $4 } END { printf "%d\n", total }' "$sections_tsv")

delta_stripped_bytes=0
base_stripped_bytes=0
candidate_stripped_bytes=0

if [ -n "$COMPARE_BASE" ]; then
    base_total_bytes=$(wc -c < "$COMPARE_BASE" | tr -d ' \t\r\n')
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
    base_format=$(cat "$base_sections_tsv.format" 2>/dev/null || printf 'unknown')

    if [ "$cand_stripped_applied" = yes ]; then
        cand_delta_sections_tsv="$tmp_dir/cand-stripped-sections.tsv"
        parse_sections_for_binary "$cand_measured_path" "$cand_delta_sections_tsv" cand-stripped
    else
        cand_delta_sections_tsv=$sections_tsv
    fi

    delta_total_bytes=$((binary_bytes - base_total_bytes))
    delta_stripped_bytes=$((candidate_stripped_bytes - base_stripped_bytes))
    src_tl_lines=$(count_compiler_source_lines)
    candidate_text_bytes=$(LC_ALL=C awk -F '\t' '$2 == ".text" { total += $3 } END { printf "%d\n", total + 0 }' "$cand_delta_sections_tsv")
    bytes_per_src_line=$(LC_ALL=C awk -v b="$candidate_stripped_bytes" -v l="$src_tl_lines" 'BEGIN { printf "%.4f\n", (l > 0 ? b / l : 0) }')
    text_bytes_per_src_line=$(LC_ALL=C awk -v b="$candidate_text_bytes" -v l="$src_tl_lines" 'BEGIN { printf "%.4f\n", (l > 0 ? b / l : 0) }')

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
    | awk -F '\t' '{ printf "%s\t%s\t%s\n", $2, $3, $4 }'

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
    cat "$tmp_dir/delta-sections.tsv"
fi

echo
cat "$tmp_dir/binary.out"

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
