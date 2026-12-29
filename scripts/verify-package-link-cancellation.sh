#!/usr/bin/env sh
# Linux regression for #10385 & #7424: SIGTERM to a package build waiting on
# its sealed external linker reaps the linker, removes the unpublished stage
# and exits 143. A retry links the same executable as a clean build.
# For Linux discovery (`toolchain discover-linux`), SIGTERM and process-group
# SIGINT reap the probe tree; a subsequent build under the selected stored
# profile runs zero driver probes and handles mid-preparation SIGTERM cleanly.
# Run with TYPELISP_BIN set to a bootstrapped compiler.
set -eu
export LC_ALL=C

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"
GATE_FAIL_PREFIX='package link cancellation: '
. "$ROOT/scripts/lib-gate.sh"
gate_compiler
gate_compiler_absolute
gate_require_compiler

WORK_ROOT="$ROOT/target/exp/package-link-cancellation"
mkdir -p "$WORK_ROOT"
WORK=$(mktemp -d "$WORK_ROOT/run.XXXXXX")
mkdir -p "$WORK/config/typelisp" "$WORK/tmp" "$WORK/pkg/src" "$WORK/xwin/vc" "$WORK/xwin/ucrt" "$WORK/xwin/um"
export XDG_CONFIG_HOME="$WORK/config"
export XDG_CACHE_HOME="$WORK/cache"
export TMPDIR="$WORK/tmp"
printf '{"version":1,"jobs":1}\n' > "$XDG_CONFIG_HOME/typelisp/config.json"

# Native libraries select the sealed external Windows linker on Windows and
# the internal dynamic ELF linker (under the selected sealed profile) on Linux.
cat > "$WORK/pkg/typelisp.pkg" <<'PKG'
(package (name "link_cancel") (version "1") (kind bin)
  (link (linux-libraries "c") (windows-libraries "kernel32")))
PKG
cat > "$WORK/pkg/src/main.tl" <<'TL'
(define (main) : i64 7)
TL

# Stand-in sealed Windows linker (real ELF binary so toolchain import-windows
# seals it): parses /OUT: from argv (and @rsp), writes a fixed image, and when
# the hold marker file exists records its pid and holds.
cat > "$WORK/holding-link.c" <<'C'
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
static void parse_arg(const char *s, char *out, size_t n) {
    if (strncmp(s, "/OUT:", 5) == 0 || strncmp(s, "-OUT:", 5) == 0 ||
        strncmp(s, "/out:", 5) == 0 || strncmp(s, "-out:", 5) == 0) {
        strncpy(out, s + 5, n - 1);
        out[n - 1] = '\0';
    }
}
int main(int argc, char **argv) {
    char out[4096] = {0};
    for (int i = 1; i < argc; i++) {
        if (argv[i][0] == '@') {
            FILE *f = fopen(argv[i] + 1, "r");
            if (!f) continue;
            char line[4096];
            while (fgets(line, sizeof(line), f)) {
                size_t len = strlen(line);
                while (len > 0 && (line[len - 1] == '\n' || line[len - 1] == '\r' || line[len - 1] == '"'))
                    line[--len] = '\0';
                char *p = line;
                if (*p == '"') p++;
                parse_arg(p, out, sizeof(out));
            }
            fclose(f);
        } else {
            parse_arg(argv[i], out, sizeof(out));
        }
    }
    if (!out[0]) { fprintf(stderr, "holding link: no /OUT:\n"); return 2; }
    FILE *of = fopen(out, "wb");
    if (!of) return 2;
    fputs("stand-in windows image\n", of);
    fclose(of);
    if (access(HOLD_MARKER, F_OK) == 0) {
        FILE *pf = fopen(PID_TMP, "w");
        if (pf) { fprintf(pf, "%ld\n", (long)getpid()); fclose(pf); rename(PID_TMP, PID_FILE); }
        for (;;) sleep(120);
    }
    return 0;
}
C
cc -O1 \
    -DHOLD_MARKER="\"$WORK/hold-win\"" \
    -DPID_TMP="\"$WORK/linker.pid.tmp\"" \
    -DPID_FILE="\"$WORK/linker.pid\"" \
    "$WORK/holding-link.c" -o "$WORK/lld-link"
cp "$WORK/lld-link" "$WORK/llvm-lib"

for f in vc/libcmt.lib vc/libvcruntime.lib vc/msvcrt.lib vc/vcruntime.lib ucrt/libucrt.lib ucrt/ucrt.lib um/kernel32.lib; do
    printf '!<arch>\nfixture\n' > "$WORK/xwin/$f"
done
"$COMPILER" toolchain import-windows \
    --vc-lib "$WORK/xwin/vc" --ucrt-lib "$WORK/xwin/ucrt" --um-lib "$WORK/xwin/um" \
    --linker "$WORK/lld-link" --archiver "$WORK/llvm-lib" \
    --family llvm --toolset-version 14.44.35207 --sdk-version 10.0.26100.0 \
    --crt-modes md --profile-id hold-win --store --select md.console >/dev/null

out="$WORK/pkg/target/dev"
set -- "$COMPILER" build --manifest-path "$WORK/pkg/typelisp.pkg" --target windows-x86_64 \
    --message-format json

"$@" > "$WORK/reference.ndjson"
[ -f "$out/link_cancel.exe" ] || fail "reference build did not produce the executable"
cp "$out/link_cancel.exe" "$WORK/reference"
rm -rf "$WORK/pkg/target"

: > "$WORK/hold-win"
# `exec` keeps the build as the background job itself, so `$!` names it.
(exec env --default-signal=INT,TERM "$@" \
    > "$WORK/cancelled.ndjson" 2> "$WORK/cancelled.err") &
build=$!
attempt=0
while [ ! -s "$WORK/linker.pid" ]; do
    kill -0 "$build" 2>/dev/null || fail "build exited before the linker held"
    [ "$attempt" -lt 600 ] || { kill -KILL "$build"; fail "linker never held"; }
    sleep 0.1
    attempt=$((attempt + 1))
done
linker=$(cat "$WORK/linker.pid")
kill -TERM "$build"
status=0
wait "$build" || status=$?
[ "$status" = 143 ] || fail "cancelled build exited $status, expected 143"

# The build drains the linker before its signal is delivered; allow the
# kernel a moment to retire the zombie of an adopted descendant.
attempt=0
while kill -0 "$linker" 2>/dev/null; do
    [ "$attempt" -lt 30 ] || { kill -KILL "$linker"; fail "linker $linker survived cancellation"; }
    sleep 0.1
    attempt=$((attempt + 1))
done
for stage in "$out"/.generations/.stage-* "$out"/*.generation.stage-*; do
    [ ! -e "$stage" ] || fail "cancelled build left staging $stage"
done
[ ! -e "$out/link_cancel.exe" ] || fail "cancelled build published an executable"
if grep -F '"kind":"artifact"' "$WORK/cancelled.ndjson"; then
    fail "cancelled build reported an artifact"
fi
rm -f "$WORK/hold-win"

"$@" > "$WORK/retry.ndjson"
cmp "$WORK/reference" "$out/link_cancel.exe" || fail "retry linked a different executable"
for stage in "$out"/.generations/.stage-* "$out"/*.generation.stage-*; do
    [ ! -e "$stage" ] || fail "retry left staging $stage"
done

# The Linux stand-in driver. Probes run with an exact environment, so the
# hold marker, pid file and host driver are compiled in. Discovery resolves
# the driver's tools beside it; copies keep each a regular file.
host_cc=$(command -v cc) || fail "no host cc"
host_cc=$(readlink -f "$host_cc")
case "$("$host_cc" --version)" in
    *clang*) dialect=clang ;;
    *) dialect=gcc ;;
esac
mkdir -p "$WORK/driver"
cat > "$WORK/holding-cc.c" <<'C'
#include <stdio.h>
#include <unistd.h>
int main(int argc, char **argv) {
    (void)argc;
    FILE *probes = fopen(HOLD_PID ".probes", "a");
    if (!probes || fputc('x', probes) == EOF || fclose(probes)) return 4;
    if (access(HOLD_MARKER, F_OK) == 0) {
        FILE *pid = fopen(HOLD_PID ".tmp", "w");
        if (!pid) return 3;
        fprintf(pid, "%ld\n", (long)getpid());
        fclose(pid);
        rename(HOLD_PID ".tmp", HOLD_PID);
        for (;;) pause();
    }
    argv[0] = HOST_CC;
    execv(HOST_CC, argv);
    return 127;
}
C
"$host_cc" -O1 -DHOLD_MARKER="\"$WORK/hold\"" -DHOLD_PID="\"$WORK/probe.pid\"" \
    -DHOST_CC="\"$host_cc\"" "$WORK/holding-cc.c" -o "$WORK/driver/cc"
for tool in as ld ar; do
    path=$(command -v "$tool") || fail "no host $tool"
    cp "$(readlink -f "$path")" "$WORK/driver/$tool"
done

check_dynamic_events() {
    jq -es --argjson statuses "$2" '
        ([.[] | select(.kind=="link-plan")] | length == 1)
        and [.[] | select(.kind=="native-tool" and .role=="linker"
                     and .tool=="typelisp-dynamic-elf-v1") | .exit_code] == $statuses
    ' "$1" >/dev/null || fail "expected one link plan and Linux linker statuses $2 in $1"
}

# await_probe BUILD: wait until the stand-in holds a probe; print its pid.
await_probe() {
    attempt=0
    while [ ! -s "$WORK/probe.pid" ]; do
        kill -0 "$1" 2>/dev/null || fail "process exited before a probe held"
        [ "$attempt" -lt 600 ] || { kill -KILL "$1"; fail "probe never held"; }
        sleep 0.1
        attempt=$((attempt + 1))
    done
    cat "$WORK/probe.pid"
}

# assert_reaped PID: the held probe is gone shortly after the process exits.
assert_reaped() {
    attempt=0
    while kill -0 "$1" 2>/dev/null; do
        [ "$attempt" -lt 30 ] || { kill -KILL "$1"; fail "probe $1 survived cancellation"; }
        sleep 0.1
        attempt=$((attempt + 1))
    done
}

# Discover and select the stand-in driver profile, then verify zero-probe
# builds, freshness, missing-library failure isolation, and mid-preparation
# SIGTERM cancellation.
probes="$WORK/probe.pid.probes"
rm -rf "$WORK/pkg/target"
"$COMPILER" toolchain discover-linux --driver "$WORK/driver/cc" --dialect "$dialect" \
    --scratch "$WORK/tmp" --runtime-floor 2.17 --profile-id counted --store --select dyn-nonpie \
    > "$WORK/selection"
[ -s "$probes" ] || fail "discover-linux did not record probes"

set -- "$COMPILER" build --manifest-path "$WORK/pkg/typelisp.pkg"
export XDG_CACHE_HOME=/dev/null
: > "$probes"
"$@" --message-format json > "$WORK/linux-reference.ndjson"
check_dynamic_events "$WORK/linux-reference.ndjson" '[0]'
[ ! -s "$probes" ] || fail "selected build ran the driver"
status=0
"$out/link_cancel" || status=$?
[ "$status" = 7 ] || fail "Linux executable exited $status, expected 7"
cp "$out/link_cancel" "$WORK/selected-reference"

"$@" > "$WORK/reused"
grep -q '^Fresh ' "$WORK/reused" || fail "selected profile missed"
"$@" --message-format json > "$WORK/fresh.ndjson"
check_dynamic_events "$WORK/fresh.ndjson" '[]'
[ ! -s "$probes" ] || fail "fresh build ran the driver"

sed -i 's/(linux-libraries "c")/(linux-libraries "tl_missing_link_cancel")/' "$WORK/pkg/typelisp.pkg"
if "$@" --message-format json > "$WORK/missing.ndjson" 2> "$WORK/missing.err"; then
    fail "missing library was accepted"
fi
check_dynamic_events "$WORK/missing.ndjson" '[1]'
cmp "$WORK/selected-reference" "$out/link_cancel" || fail "failed preparation changed the executable"

# Deliver SIGTERM on return from opening a nested script during preparation.
command -v gdb >/dev/null || fail "this regression requires GDB"
mkdir -p "$WORK/nested/vendor"
cp -r "$WORK/pkg/src" "$WORK/nested/"
cat > "$WORK/nested/typelisp.pkg" <<'PKG'
(package (name "nested") (version "1") (kind bin)
  (link (linux-search-paths "vendor") (linux-libraries "wrap")))
PKG
printf 'INPUT(hidden.so)\n' > "$WORK/nested/vendor/libwrap.so"
printf 'INPUT(hidden.o)\n' > "$WORK/nested/vendor/hidden.so"
printf '.section .note.GNU-stack,"",@progbits\n' | as -o "$WORK/nested/vendor/hidden.o"
cat > "$WORK/nested.gdb" <<'GDB'
set confirm off
set disable-randomization off
set debuginfod enabled off
set startup-with-shell off
handle SIGTERM nostop noprint pass
catch syscall openat
commands
  silent
  if (long) $rax >= 0 && $_regex((char *) $rsi, ".*/vendor/hidden[.]so$")
    disable 1
    pipe info inferiors | awk '$1 == "*" && $3 == "process" { print $4 }' | xargs -r kill -s TERM
  end
  continue
end
run
GDB
set -- "$COMPILER" build --manifest-path "$WORK/nested/typelisp.pkg" --message-format json
gdb -nx -batch -x "$WORK/nested.gdb" --args "$@" > "$WORK/nested.log" 2>&1
grep -q 'Program terminated with signal SIGTERM' "$WORK/nested.log" || fail "nested build missed SIGTERM"
[ -z "$(ls -A "$WORK/nested/target/dev" 2>/dev/null || true)" ] || fail "interrupted preparation left outputs"
"$@" > "$WORK/nested-retry.ndjson"
check_dynamic_events "$WORK/nested-retry.ndjson" '[0]'
"$@" > "$WORK/nested-hit.ndjson"
check_dynamic_events "$WORK/nested-hit.ndjson" '[]'
[ ! -s "$probes" ] || fail "selected build ran the driver"

rm -rf "$WORK"
echo "package link cancellation passed"
