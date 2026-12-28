#!/usr/bin/env sh
# Linux regression for #10385: SIGTERM to a package build waiting on its host
# linker reaps the linker, removes the unpublished stage and exits 143. A
# retry links the same executable as a clean build.
# A Linux C-runtime link is internal since C282, so the host linker is the
# Windows target's: a deterministic stand-in writes its /OUT: image, and in
# the cancelled build then holds. For the Linux target the link probes the
# configured C driver for its toolchain profile: a native stand-in driver
# runs the host `cc` for each probe and holds in the cancelled build, which
# must reap the probe tree the same way. A direct build interrupted from its
# terminal (SIGINT to its process group) also leaves no probe behind.
# The user cache holds the stored toolchain profile; each held build starts
# from an empty one so discovery runs its probes.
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
mkdir -p "$WORK/config/typelisp" "$WORK/tmp" "$WORK/pkg/src"
export XDG_CONFIG_HOME="$WORK/config"
export XDG_CACHE_HOME="$WORK/cache"
export TMPDIR="$WORK/tmp"
printf '{"version":1,"jobs":1}\n' > "$XDG_CONFIG_HOME/typelisp/config.json"

# A native library selects the configured host linker for a Windows target
# instead of the in-process PE linker.
cat > "$WORK/pkg/typelisp.pkg" <<'PKG'
(package (name "link_cancel") (version "1") (kind bin)
  (link (libraries "c")))
PKG
cat > "$WORK/pkg/src/main.tl" <<'TL'
(define (main) : i64 7)
TL

# The stand-in writes a fixed image, then with HOLD_PID keeps its own pid
# while it holds, so the gate can see whether the build reaped it.
cat > "$WORK/holding-link" <<'SH'
#!/bin/sh
out=
for arg in "$@"; do
    case "$arg" in
        /OUT:*) out=${arg#/OUT:} ;;
    esac
done
[ -n "$out" ] || { echo "holding link: no /OUT:" >&2; exit 2; }
printf 'stand-in windows image\n' > "$out"
if [ -n "${HOLD_PID:-}" ]; then
    printf '%s\n' "$$" > "$HOLD_PID.tmp"
    mv "$HOLD_PID.tmp" "$HOLD_PID"
    exec sleep 120
fi
SH
chmod +x "$WORK/holding-link"

out="$WORK/pkg/target/dev"
set -- "$COMPILER" build --manifest-path "$WORK/pkg/typelisp.pkg" --target windows-x86_64 \
    --message-format json

TYPELISP_WINDOWS_LINK="$WORK/holding-link" "$@" > "$WORK/reference.ndjson"
[ -f "$out/link_cancel.exe" ] || fail "reference build did not produce the executable"
cp "$out/link_cancel.exe" "$WORK/reference"
rm -rf "$WORK/pkg/target"

# `exec` keeps the build as the background job itself, so `$!` names it.
(exec env --default-signal=INT,TERM HOLD_PID="$WORK/linker.pid" \
    TYPELISP_WINDOWS_LINK="$WORK/holding-link" "$@" \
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

TYPELISP_WINDOWS_LINK="$WORK/holding-link" "$@" > "$WORK/retry.ndjson"
cmp "$WORK/reference" "$out/link_cancel.exe" || fail "retry linked a different executable"
for stage in "$out"/.generations/.stage-* "$out"/*.generation.stage-*; do
    [ ! -e "$stage" ] || fail "retry left staging $stage"
done

# The Linux stand-in driver. Probes run with an exact environment, so the
# hold marker, pid file and host driver are compiled in. Discovery resolves
# the driver's tools beside it; copies keep each a regular file.
host_cc=$(command -v cc) || fail "no host cc"
host_cc=$(readlink -f "$host_cc")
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
set -- "$COMPILER" build --manifest-path "$WORK/pkg/typelisp.pkg" --message-format json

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
        kill -0 "$1" 2>/dev/null || fail "build exited before a probe held"
        [ "$attempt" -lt 600 ] || { kill -KILL "$1"; fail "probe never held"; }
        sleep 0.1
        attempt=$((attempt + 1))
    done
    cat "$WORK/probe.pid"
}

# assert_reaped PID: the held probe is gone shortly after the build exits.
assert_reaped() {
    attempt=0
    while kill -0 "$1" 2>/dev/null; do
        [ "$attempt" -lt 30 ] || { kill -KILL "$1"; fail "probe $1 survived cancellation"; }
        sleep 0.1
        attempt=$((attempt + 1))
    done
}

rm -rf "$WORK/pkg/target"
TYPELISP_LINUX_CC="$WORK/driver/cc" "$@" > "$WORK/linux-reference.ndjson"
check_dynamic_events "$WORK/linux-reference.ndjson" '[0]'
probes="$WORK/probe.pid.probes"
[ -s "$probes" ] || fail "driver did not record discovery"
mv "$probes" "$WORK/discovery"
status=0
"$out/link_cancel" || status=$?
[ "$status" = 7 ] || fail "Linux executable exited $status, expected 7"
cp "$out/link_cancel" "$WORK/linux-reference"
rm -rf "$WORK/pkg/target"

rm -rf "$XDG_CACHE_HOME"
: > "$WORK/hold"
(exec env --default-signal=INT,TERM TYPELISP_LINUX_CC="$WORK/driver/cc" "$@" \
    > "$WORK/linux-cancelled.ndjson" 2> "$WORK/linux-cancelled.err") &
build=$!
probe=$(await_probe "$build")
kill -TERM "$build"
status=0
wait "$build" || status=$?
[ "$status" = 143 ] || fail "cancelled Linux build exited $status, expected 143"
assert_reaped "$probe"
check_dynamic_events "$WORK/linux-cancelled.ndjson" '[null]'
for stage in "$out"/.generations/.stage-* "$out"/*.generation.stage-*; do
    [ ! -e "$stage" ] || fail "cancelled Linux build left staging $stage"
done
[ ! -e "$out/link_cancel" ] || fail "cancelled Linux build published an executable"
if grep -F '"kind":"artifact"' "$WORK/linux-cancelled.ndjson"; then
    fail "cancelled Linux build reported an artifact"
fi

# A direct build interrupted from its terminal: SIGINT reaches its process
# group, never the probe's own contained group. The gate has no job control
# (CI has no tty), so the build leads a session of its own: a background
# command is no group leader, so setsid makes it one in place, keeping `$!`.
# The external `kill` takes a negative process group id portably.
rm -f "$WORK/probe.pid"
rm -rf "$XDG_CACHE_HOME"
printf '%s\n' '(define (main) : i64 7)' > "$WORK/direct.tl"
setsid env --default-signal=INT,TERM TYPELISP_LINUX_CC="$WORK/driver/cc" "$COMPILER" build \
    "$WORK/direct.tl" -o "$WORK/direct" --link-lib c \
    > "$WORK/direct.out" 2> "$WORK/direct.err" &
build=$!
probe=$(await_probe "$build")
group=$(ps -o pgid= -p "$build" | tr -d ' ')
[ "$group" = "$build" ] || { kill -KILL "$build"; fail "direct build $build is not its process group's leader ($group)"; }
env kill -s INT -- "-$build"
status=0
wait "$build" || status=$?
[ "$status" = 130 ] || fail "interrupted direct build exited $status, expected 130"
assert_reaped "$probe"
[ ! -e "$WORK/direct" ] || fail "interrupted direct build published an executable"
rm "$WORK/hold"

TYPELISP_LINUX_CC="$WORK/driver/cc" "$@" > "$WORK/linux-retry.ndjson"
cmp "$WORK/linux-reference" "$out/link_cancel" || fail "Linux retry linked a different executable"
for stage in "$out"/.generations/.stage-* "$out"/*.generation.stage-*; do
    [ ! -e "$stage" ] || fail "Linux retry left staging $stage"
done

# Observe actual driver executions, including discovery before a proposed
# cache hit. A missing ambient store forces a rebuild even if discovery
# reproduces the previous profile. A selected generation needs no cache.
export TYPELISP_LINUX_CC="$WORK/driver/cc"
set -- "$COMPILER" build --manifest-path "$WORK/pkg/typelisp.pkg"
: > "$probes"
"$@" > "$WORK/reused"
grep -q '^Fresh ' "$WORK/reused" || fail "revalidated profile missed"
[ ! -s "$probes" ] || fail "ambient hit ran the driver"
export XDG_CACHE_HOME=/dev/null
for attempt in 1 2; do
    : > "$probes"
    "$@" > "$WORK/uncached"
    grep -q '^Built ' "$WORK/uncached" || fail "discovery reported a hit"
    cmp "$WORK/discovery" "$probes" || fail "expected one discovery on uncached build $attempt"
done
case "$("$host_cc" --version)" in
    *clang*) dialect=clang ;;
    *) dialect=gcc ;;
esac
"$COMPILER" toolchain discover-linux --driver "$TYPELISP_LINUX_CC" --dialect "$dialect" \
    --scratch "$WORK/tmp" --runtime-floor 2.17 --profile-id counted --store --select dyn-nonpie \
    > "$WORK/selection"
: > "$probes"
"$@" > "$WORK/selected"
grep -q '^Built ' "$WORK/selected" || fail "changed profile reported a hit"
"$@" > "$WORK/reused"
grep -q '^Fresh ' "$WORK/reused" || fail "selected profile missed"
"$@" --message-format json > "$WORK/fresh.ndjson"
check_dynamic_events "$WORK/fresh.ndjson" '[]'
cp "$out/link_cancel" "$WORK/selected-reference"
sed -i 's/(libraries "c")/(libraries "tl_missing_link_cancel")/' "$WORK/pkg/typelisp.pkg"
if "$@" --message-format json > "$WORK/missing.ndjson" 2> "$WORK/missing.err"; then
    fail "missing library was accepted"
fi
check_dynamic_events "$WORK/missing.ndjson" '[1]'
cmp "$WORK/selected-reference" "$out/link_cancel" || fail "failed preparation changed the executable"

# Deliver SIGTERM on return from opening a nested script, after discovery
# and before the successful preparation unmasks pending signals. As in the
# archive cancellation gate, stop at the syscall to avoid racing the build.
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
grep '^{' "$WORK/nested.log" > "$WORK/nested.ndjson" || fail "nested cancellation lost events"
check_dynamic_events "$WORK/nested.ndjson" '[null]'
[ -z "$(ls -A "$WORK/nested/target/dev")" ] || fail "interrupted preparation left outputs"
"$@" > "$WORK/nested-retry.ndjson"
check_dynamic_events "$WORK/nested-retry.ndjson" '[0]'
"$@" > "$WORK/nested-hit.ndjson"
check_dynamic_events "$WORK/nested-hit.ndjson" '[]'
[ ! -s "$probes" ] || fail "selected build ran the driver"

rm -rf "$WORK"
echo "package link cancellation passed"
