#!/bin/sh
# Exercise the installed compiler from a directory outside the checkout.
set -eu
ROOT=$(CDPATH='' cd -- "$(dirname -- "$0")/.." && pwd -P)
. "$ROOT/scripts/lib-native-link.sh"
native_link_detect_host

fail() { echo "[cross-static-link] $*" >&2; exit 1; }

gate_compiler
gate_compiler_absolute
gate_require_compiler
sysroot=$(dirname -- "$COMPILER")
case "$NL_HOST_OS" in
    linux)
        host_triple=x86_64-unknown-linux-gnu
        target=windows-x86_64
        route=typelisp-static-pe-v1
        exe=.exe
        archive=cross_dep.lib
        archive_profile=ms-coff-lib-v1
        archive_format=COFF-x86-64
        ;;
    windows)
        host_triple=x86_64-pc-windows-msvc
        target=linux-x86_64
        route=typelisp-static-elf-v1
        exe=
        archive=libcross_dep.a
        archive_profile=gnu-ar-v1
        archive_format=elf64-x86-64
        ;;
esac
if [ "$NL_HOST_OS" = linux ] && ! command -v llvm-readobj >/dev/null 2>&1; then
    for reader in $(printf '%s\n' /usr/lib/llvm-*/bin/llvm-readobj | LC_ALL=C sort -Vr); do
        if [ -x "$reader" ]; then
            PATH="${reader%/*}:$PATH"
            break
        fi
    done
fi
for tool in jq llvm-readobj; do
    command -v "$tool" >/dev/null || fail "requires $tool for independent verification"
done

temp_parent=$(to_unix_path "${RUNNER_TEMP:-${TMPDIR:-/tmp}}")
temp_parent=$(CDPATH='' cd -- "$temp_parent" && pwd -P)
case "$temp_parent/" in "$ROOT/"*) fail "temporary directory must be outside the checkout";; esac
run=$(mktemp -d "$temp_parent/typelisp-cross.XXXXXX")
trap '
    status=$?
    if [ "$status" -eq 0 ]; then
        rm -rf "$run"
    else
        echo "[cross-static-link] logs and artifacts retained in $run" >&2
    fi
' EXIT
trap 'exit 1' HUP INT TERM
mkdir -p "$run/install/lib" "$run/no-tools"
cp "$COMPILER" "$run/install/typelisp$NL_BIN_EXT"
cp -R "$sysroot/lib/$host_triple" "$run/install/lib/"
test -s "$run/install/lib/$host_triple/stdlib.tli"
test -s "$run/install/lib/$host_triple/libstdlib.a"
cp -R "$ROOT/tests/fixtures/cross-static-link" "$run/work"
installed="$run/install/typelisp$NL_BIN_EXT"
missing_tool=$(to_windows_path "$run/no-tools/tool-must-not-run.exe")
unset TYPELISP_SYSROOT TYPELISP_STDLIB_ROOT LIB LIBPATH LIBRARY_PATH LD_LIBRARY_PATH COMPILER_PATH GCC_EXEC_PREFIX SDKROOT
cd "$run/work"

denied_build() {
    PATH="$run/no-tools" TYPELISP_WINDOWS_LINK="$missing_tool" \
        TYPELISP_WINDOWS_LIB="$missing_tool" TYPELISP_LINUX_CC="$missing_tool" \
        "$installed" build --target "$target" --message-format json "$@"
}

build() {
    log=$1
    shift
    denied_build "$@" > "$log.events" 2> "$log.stderr" || {
        cat "$log.events" "$log.stderr" >&2
        fail "$log build failed ($NL_BOOTSTRAP_TARGET -> $target)"
    }
}

assert_events() {
    log=$1
    shift
    jq -se --arg target "$target" "$@" "$log.events" >/dev/null || {
        cat "$log.events" "$log.stderr" >&2
        fail "unexpected $log events"
    }
}

# A foreign link request must reach the host-linker branch and fail to spawn;
# for Linux it is the internal dynamic link (C282), which fails closed when
# the C driver it takes its sealed profile from is missing. On Windows the
# Linux C-driver override names an absolute missing executable, since
# CreateProcess can search locations beyond PATH.
if denied_build single.tl --link-lib typelisp_cross_denial_control -o "denied$exe" \
    > denial.events 2> denial.stderr; then
    fail "the denied host linker unexpectedly ran"
fi
test ! -e "denied$exe"
if [ "$target" = linux-x86_64 ]; then
    assert_events denial '
        any(.[]; .kind == "native-tool" and .target == $target and .role == "linker"
            and .tool == "typelisp-dynamic-elf-v1" and .exit_code == 1)
        and any(.[]; .kind == "command-status" and .command == "build" and .exit_code != 0)
    '
    # The failure names the C driver, in the JSON events or on stderr.
    cat denial.events denial.stderr | grep -Eq 'toolchain discovery of|the C driver' || {
        cat denial.events denial.stderr >&2
        fail "the missing C driver was not reported ($NL_BOOTSTRAP_TARGET -> $target)"
    }
else
    assert_events denial --arg missing 'tool-must-not-run.exe' '
        any(.[]; .kind == "native-tool" and .target == $target and .role == "linker"
            and (.tool | endswith($missing)) and .exit_code == null)
        and any(.[]; .kind == "command-status" and .command == "build" and .exit_code != 0)
    '
fi
echo "[cross-static-link] verified host linker spawn denial ($NL_BOOTSTRAP_TARGET -> $target)"

require_link() {
    assert_events "$1" --arg route "$route" --arg archive "${2:-}" '
        [.[] | select(.kind == "native-tool")] as $tools |
        [.[] | select(.kind == "link-plan" and .target == $target)] as $plans |
        ($tools | length) == 1
        and ($tools[0] | .target == $target and .role == "linker"
            and .tool == $route and .exit_code == 0)
        and ($plans | length) == 1
        and ([$plans[0].inputs[] | select(.kind == "archive") | .value] as $archives
            | if $archive == "" then $archives == []
              else ($archives | length) == 1 and ($archives[0] | endswith($archive))
              end)
    '
}

inspect_binary() {
    binary=$1
    case "$target" in
        windows-x86_64)
            llvm-readobj --file-headers --unwind --coff-imports --coff-resources "$binary" > "$binary.readobj"
            grep -Fq 'Machine: IMAGE_FILE_MACHINE_AMD64' "$binary.readobj"
            grep -Fq 'Magic: 0x20B' "$binary.readobj"
            grep -Fq 'RuntimeFunction {' "$binary.readobj"
            grep -Fiq 'Name: kernel32.dll' "$binary.readobj"
            grep -Fq 'Symbol: ExitProcess' "$binary.readobj"
            grep -Eq 'Total Number of Resources: [1-9][0-9]*' "$binary.readobj"
            ;;
        linux-x86_64)
            llvm-readobj --file-headers --program-headers --notes "$binary" > "$binary.readobj"
            grep -Fq 'Format: elf64-x86-64' "$binary.readobj"
            grep -Fq 'Type: Executable' "$binary.readobj"
            grep -Fq 'Type: PT_LOAD' "$binary.readobj"
            grep -Fq 'Type: PT_GNU_STACK' "$binary.readobj"
            grep -Fq 'Type: PT_NOTE' "$binary.readobj"
            grep -Eq 'Build ID: [[:xdigit:]]{64}[[:space:]]*$' "$binary.readobj"
            if grep -Eq 'Type: PT_(INTERP|DYNAMIC)' "$binary.readobj"; then
                fail "$binary requests dynamic loading"
            fi
            ;;
    esac
}

build single single.tl -o "single$exe"
require_link single
inspect_binary "single$exe"

build graph --manifest-path app/typelisp.pkg
require_link graph "$archive"
app="app/target/dev/cross_app$exe"
lib="dep/target/dev/deps/$archive"
for inputs in "$lib.runtime-inputs" "$app.runtime-inputs"; do
    grep -Fq 'stdlib-mode 6:source' "$inputs" || fail "expected source stdlib in $inputs"
    grep -Fq 'stdlib-tli-sha256 4:none' "$inputs" || fail "unexpected prebuilt stdlib digest in $inputs"
done
test -s "$lib"
grep -Fq "$archive_profile" "$lib.runtime-inputs"
llvm-readobj --file-headers "$lib" > "$lib.readobj"
grep -Fq "Format: $archive_format" "$lib.readobj"
inspect_binary "$app"

cp "$app" first-executable
cp "$lib" first-archive
build repeat --manifest-path app/typelisp.pkg
for state in rebuilt fresh; do
    log=graph
    [ "$state" != fresh ] || log=repeat
    assert_events "$log" --arg state "$state" --arg archive "$archive" --arg exe "cross_app$exe" '
        def artifact($package; $type; $file):
            [.[] | select(.kind == "artifact" and .target == $target
                and .package == $package and .artifact_kind == $type
                and (.path | endswith($file)))] | map(.state) == [$state];
        artifact("cross_dep"; "static-library"; $archive)
        and artifact("cross_app"; "executable"; $exe)
        and (if $state == "fresh" then all(.[]; .kind != "native-tool") else true end)
    '
done
cmp "$app" first-executable
cmp "$lib" first-archive
echo "[cross-static-link] $target single-source and package images verified; archive and executable fresh on repeat"

# Ordinary dynamic ELF operands follow aliases on either host. Compare the
# full bytes, since both the real archive and its decoy have the same size.
"$COMPILER" build elf_input.tl --stdlib-root "$ROOT/src" --stdlib-root "$ROOT/stdlib" -o "elf-input$NL_BIN_EXT"
if [ "$NL_HOST_OS" = linux ]; then
    ln -s "$lib" archive-link
    ./elf-input first-archive archive-link
    # The compiler source is in the checkout. The driver and host sysroot are
    # still the isolated installation used by the app checks.
    build compiler "$ROOT/src/main.tl" --stdlib-root "$ROOT/src" --opt-level 2 -o typelisp.exe
    require_link compiler
    inspect_binary typelisp.exe
    echo '[cross-static-link] Linux-built typelisp.exe PE32+ image verified'
else
    # Give the fixture a writable drive root without touching a real root.
    cat > check-drive.ps1 <<'PS1'
$ErrorActionPreference = 'Stop'
$root = (New-Item -ItemType Directory drive).FullName
$cwd = (New-Item -ItemType Directory "$root\cwd").FullName
Copy-Item first-archive "$root\libx.a"
$decoy = [IO.File]::ReadAllBytes("$root\libx.a")
$decoy[-1] = $decoy[-1] -bxor 1
[IO.File]::WriteAllBytes("$cwd\libx.a", $decoy)
Copy-Item first-archive "$cwd\expected.a"
New-Item -ItemType Junction -Path "$root\alias" -Target $cwd | Out-Null
try {
    New-Item -ItemType SymbolicLink -Path "$root\link.a" -Target "$root\libx.a" | Out-Null
} catch {
    Write-Host "[cross-static-link] file symlink unavailable: $_"
}
$used = [IO.Directory]::GetLogicalDrives()
$drive = 90..68 | ForEach-Object { "$([char]$_):" } | Where-Object { ($_ + "\") -notin $used } | Select-Object -First 1
if (!$drive) { throw 'No free test drive' }
subst.exe $drive $root
if ($LASTEXITCODE) { throw 'Cannot map test drive' }
try {
    function Check-Operand($reference, $operand) {
        $p = Start-Process -FilePath "$PWD\elf-input.exe" -WorkingDirectory "$drive\cwd" `
            -ArgumentList $reference,$operand -NoNewWindow -Wait -PassThru
        if ($p.ExitCode) { throw "Wrong archive for $operand ($($p.ExitCode))" }
    }
    Check-Operand expected.a "$drive\libx.a"
    Check-Operand libx.a "${drive}libx.a"
    Check-Operand expected.a "$drive\alias\expected.a"
    if (Test-Path "$root\link.a") { Check-Operand expected.a "$drive\link.a" }
} finally {
    subst.exe $drive /D
    if ($LASTEXITCODE) { throw 'Cannot remove test drive' }
}
PS1
    pwsh -NoLogo -NoProfile -File check-drive.ps1
fi
