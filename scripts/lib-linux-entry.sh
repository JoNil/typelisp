# lib-linux-entry.sh - helpers for direct GNU ld links of TypeLisp assembly.
#
# Source it (not exec): `. "$ROOT/scripts/lib-linux-entry.sh"`. POSIX sh only.

linux_entry_symbol_for_asm() {
    _tle_asm=$1
    for _tle_symbol in _tl_start _start; do
        if grep -q "^${_tle_symbol}:$" "$_tle_asm"; then
            printf '%s\n' "$_tle_symbol"
            return $?
        else
            _tle_status=$?
            # No match keeps the legacy/default fallback; read/tool errors
            # must stop the dependent link, including when errexit is off.
            [ "$_tle_status" -eq 1 ] || return "$_tle_status"
        fi
    done
    printf '%s\n' _tl_start
}

# Map an optimization level (`s`, `-Os`, or anything else) to its sysroot
# archive basename. Sets STDLIB_ARCHIVE_NAME.
stdlib_archive_name_for_opt() {
    case "${1:-}" in
        s | -Os) STDLIB_ARCHIVE_NAME=libstdlib-s.a ;;
        *) STDLIB_ARCHIVE_NAME=libstdlib.a ;;
    esac
}

# Resolve the sysroot static stdlib archive for triple `$1` beside compiler `$2`
# (defaulting to $COMPILER) and optimization level `$3` (`s`/`-Os` selects
# libstdlib-s.a, anything else selects libstdlib.a) into STDLIB_ARCHIVE_PATH,
# empty when none exists. The answer is cached per triple, compiler,
# TYPELISP_SYSROOT and selected archive name, so a script that resolves once in
# its own shell pays the directory probe once per run; command-substitution
# callers then inherit the cached answer.
stdlib_archive_resolve_triple() {
    _ls_triple=$1
    _ls_compiler=${2:-${COMPILER:-}}
    stdlib_archive_name_for_opt "${3:-}"
    _ls_key="$_ls_triple|$_ls_compiler|${TYPELISP_SYSROOT:-}|$STDLIB_ARCHIVE_NAME"
    if [ "$_ls_key" = "${_LS_ARCHIVE_KEY_1:-}" ]; then
        STDLIB_ARCHIVE_PATH=$_LS_ARCHIVE_PATH_1
        return 0
    fi
    if [ "$_ls_key" = "${_LS_ARCHIVE_KEY_2:-}" ]; then
        STDLIB_ARCHIVE_PATH=$_LS_ARCHIVE_PATH_2
        return 0
    fi
    STDLIB_ARCHIVE_PATH=""
    if [ "${TYPELISP_SYSROOT:-}" = "none" ]; then
        :
    elif [ -n "${TYPELISP_SYSROOT:-}" ]; then
        if [ -f "$TYPELISP_SYSROOT/lib/$_ls_triple/$STDLIB_ARCHIVE_NAME" ]; then
            STDLIB_ARCHIVE_PATH="$TYPELISP_SYSROOT/lib/$_ls_triple/$STDLIB_ARCHIVE_NAME"
        fi
    elif [ -n "$_ls_compiler" ]; then
        case $_ls_compiler in
            */*) _ls_cdir=${_ls_compiler%/*} ;;
            *) _ls_cdir=. ;;
        esac
        _ls_cdir=$(CDPATH= cd -- "${_ls_cdir:-/}" 2>/dev/null && pwd) || _ls_cdir=""
        if [ -n "$_ls_cdir" ] && [ -f "$_ls_cdir/lib/$_ls_triple/$STDLIB_ARCHIVE_NAME" ]; then
            STDLIB_ARCHIVE_PATH="$_ls_cdir/lib/$_ls_triple/$STDLIB_ARCHIVE_NAME"
        fi
    fi
    _LS_ARCHIVE_KEY_2=${_LS_ARCHIVE_KEY_1:-}
    _LS_ARCHIVE_PATH_2=${_LS_ARCHIVE_PATH_1:-}
    _LS_ARCHIVE_KEY_1=$_ls_key
    _LS_ARCHIVE_PATH_1=$STDLIB_ARCHIVE_PATH
    return 0
}

# Every hydrated entry references the external OOM handler, either from the
# inline allocator (including seeds) or via the archive member's declaration.
# A source prelude defines the handler itself.
NL_STDLIB_ARCHIVE_REFERENCE='[[:space:]]tl_oom_abort$'
stdlib_archive_needed() {
    ! grep -q '^tl_oom_abort:$' "$1" 2>/dev/null &&
        grep -qE "$NL_STDLIB_ARCHIVE_REFERENCE" "$1" 2>/dev/null
}

# Print the sysroot static stdlib archive path when `$1` (assembly) references
# prebuilt stdlib/archive-runtime symbols and the matching sysroot archive
# exists for triple `$2` beside `$3` (compiler binary, defaulting to
# $COMPILER) for optimization level `$4` (`s`/`-Os` selects libstdlib-s.a,
# anything else selects libstdlib.a). Returns empty without running grep when
# no sysroot is present, preserving entry-caller test traces; fails loudly
# when a sysroot is present and the required archive for the assembly is
# missing.
#
# Callers that link the archive also pass `-z noexecstack`: the archive's
# members carry .note.GNU-stack, while `compile` assembly put through a bare
# `as` does not, and GNU ld (as on the Ubuntu CI runners) warns about the
# note-less object when the inputs disagree. `typelisp build` appends that
# note to Linux assembly.
stdlib_archive_for_asm_triple() {
    _ls_asm=$1
    _ls_triple=$2
    _ls_compiler=${3:-${COMPILER:-}}
    _ls_opt=${4:-}
    [ "${TYPELISP_SYSROOT:-}" = "none" ] && return 0
    stdlib_archive_resolve_triple "$_ls_triple" "$_ls_compiler" "$_ls_opt"
    if [ -z "$STDLIB_ARCHIVE_PATH" ]; then
        _ls_expected_root=${TYPELISP_SYSROOT:-}
        if [ -z "$_ls_expected_root" ] && [ -n "$_ls_compiler" ]; then
            case $_ls_compiler in
                */*) _ls_cdir=${_ls_compiler%/*} ;;
                *) _ls_cdir=. ;;
            esac
            _ls_cdir=$(CDPATH= cd -- "${_ls_cdir:-/}" 2>/dev/null && pwd) || _ls_cdir=""
            if [ -n "$_ls_cdir" ] && {
                [ -f "$_ls_cdir/lib/$_ls_triple/stdlib.tli" ] ||
                [ -f "$_ls_cdir/lib/$_ls_triple/libstdlib.a" ] ||
                [ -f "$_ls_cdir/lib/$_ls_triple/libstdlib-s.a" ];
            }; then
                _ls_expected_root=$_ls_cdir
            fi
        fi
        # Preserve entry-caller test traces: skip grep when no sysroot exists.
        [ -n "$_ls_expected_root" ] || return 0
        [ -n "$_ls_asm" ] && [ -f "$_ls_asm" ] || return 0
        if stdlib_archive_needed "$_ls_asm"; then
            echo "missing required prebuilt stdlib archive: $_ls_expected_root/lib/$_ls_triple/$STDLIB_ARCHIVE_NAME" >&2
            return 1
        fi
        return 0
    fi
    [ -n "$_ls_asm" ] && [ -f "$_ls_asm" ] || return 0
    if stdlib_archive_needed "$_ls_asm"; then
        printf '%s\n' "$STDLIB_ARCHIVE_PATH"
    fi
    return 0
}

linux_stdlib_archive_for_asm() {
    stdlib_archive_for_asm_triple "$1" "x86_64-unknown-linux-gnu" "${2:-${COMPILER:-}}" "${3:-}"
}

windows_stdlib_archive_for_asm() {
    stdlib_archive_for_asm_triple "$1" "x86_64-pc-windows-msvc" "${2:-${COMPILER:-}}" "${3:-}"
}
