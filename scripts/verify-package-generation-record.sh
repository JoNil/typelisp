#!/usr/bin/env sh
# verify-package-generation-record.sh - an executable package's outputs are
# published through one generation record (#7412): `<artifact>.generation`
# names an immutable runtime generation beneath `target/<profile>/.generations`
# and the conventional files are its copies. Checks a real `typelisp build`
# and run: the record and generation exist, a no-op build changes no byte or
# mtime, a malformed or missing record, a damaged generation (appended to or
# changed in place at the same size) or a missing copy each rebuild, a
# rebuild while the old executable runs installs the new one (on Windows a
# running image can only be renamed), a killed writer's stages and orphans
# are recovered, and `typelisp clean` removes the record and generations.
set -eu

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"

GATE_FAIL_PREFIX='FAIL: '
. "$ROOT/scripts/lib-gate.sh"
gate_compiler
gate_compiler_absolute

EXE_SUFFIX=
OBJ_SUFFIX=.o
case "$(uname -s)" in
    Linux*) HOST_OS=linux ;;
    MINGW* | MSYS* | CYGWIN*)
        HOST_OS=windows
        EXE_SUFFIX=.exe
        OBJ_SUFFIX=.obj
        ;;
    *)
        echo "package generation record verification is unsupported on this host" >&2
        exit 1
        ;;
esac

WORK="$ROOT/target/exp/package-generation-record"
rm -rf "$WORK"
mkdir -p "$WORK/pkg/src"
PKG="$WORK/pkg"
OUT="$PKG/target/dev"
EXE="$OUT/gen_app$EXE_SUFFIX"
RECORD="$EXE.generation"
GENERATIONS="$OUT/.generations"

cat > "$PKG/typelisp.pkg" <<'EOF'
(package
  (name "gen_app")
  (version "0.1.0")
  (kind "bin")
  (entry "src/main.tl"))
EOF

write_main() {
    printf '(define (main) : i64 %s)\n' "$1" > "$PKG/src/main.tl"
}

# A main that creates `started` in its working directory, then blocks until
# its stdin closes.
write_blocking_main() {
    cat > "$PKG/src/main.tl" <<EOF
(import stdlib.byte_buf)
(import stdlib.io)

(define (main) : i64
  (let
    [_ (io.try-write-file "started" (byte_buf.str-as-bytes "1"))]
    (let
      [_ (io.read-stdin-line)]
      $1)))
EOF
}

build() {
    tag=$1
    set +e
    "$COMPILER" build --manifest-path "$PKG/typelisp.pkg" >"$WORK/$tag.out" 2>"$WORK/$tag.err"
    code=$?
    set -e
    [ "$code" -eq 0 ] || fail "$tag build failed ($code): $(cat "$WORK/$tag.err")"
}

expect_report() {
    tag=$1
    word=$2
    grep -E "^$word .*target/dev/gen_app$EXE_SUFFIX\$" "$WORK/$tag.out" >/dev/null ||
        fail "$tag build did not report $word: $(cat "$WORK/$tag.out")"
}

expect_exit() {
    want=$1
    set +e
    "$EXE"
    got=$?
    set -e
    [ "$got" -eq "$want" ] || fail "built executable exited $got, expected $want"
}

# Every file below the profile directory with its checksum and mtime.
snapshot() {
    find "$OUT" -type f ! -name '*.lock' | LC_ALL=C sort | while read -r path; do
        cksum "$path"
        stat -c '%y' "$path"
    done > "$1"
}

generation_names() {
    find "$GENERATIONS" -mindepth 1 -maxdepth 1 -type d | sed 's|.*/||' | LC_ALL=C sort
}

# The runtime generation the record names.
runtime_generation() {
    sed -n 's/^runtime \([0-9a-f]\{64\}\) [0-9]*$/\1/p' "$RECORD"
}

# Fresh build: one record naming one runtime generation of five or fewer
# files whose copies are the conventional outputs.
write_main 42
build first
expect_report first Built
expect_exit 42
[ -f "$RECORD" ] || fail "build wrote no generation record"
head -n 1 "$RECORD" | grep -Fx 'typelisp package generation v2' >/dev/null ||
    fail "record has no v2 header: $(head -n 1 "$RECORD")"
RUNTIME_GEN=$(runtime_generation)
[ "$(generation_names)" = "$RUNTIME_GEN" ] ||
    fail "generations directory does not hold exactly the runtime generation: $(generation_names)"
cmp -s "$EXE" "$GENERATIONS/$RUNTIME_GEN/r$EXE_SUFFIX" ||
    fail "executable copy differs from its generation"
cmp -s "$EXE.runtime-inputs" "$GENERATIONS/$RUNTIME_GEN/f.runtime-inputs" ||
    fail "runtime-inputs copy differs from its generation"

# No-op: nothing below the profile is written.
snapshot "$WORK/noop.before"
build noop
expect_report noop Fresh
snapshot "$WORK/noop.after"
cmp -s "$WORK/noop.before" "$WORK/noop.after" || fail "no-op build changed package outputs"

# A malformed record is never trusted: the build relinks and rewrites it.
printf 'x' >> "$RECORD"
build malformed
expect_report malformed Built
expect_exit 42
build malformed-noop
expect_report malformed-noop Fresh

# A missing record (legacy outputs) is a full rebuild, not an import.
rm "$RECORD"
build missing
expect_report missing Built
[ -f "$RECORD" ] || fail "rebuild did not restore the record"

# A damaged generation is rebuilt even while the copies are intact.
printf 'x' >> "$GENERATIONS/$RUNTIME_GEN/o$OBJ_SUFFIX"
build damaged
expect_report damaged Built
[ "$(generation_names)" = "$RUNTIME_GEN" ] || fail "damaged generation was not replaced"
cmp -s "$OUT/gen_app$OBJ_SUFFIX" "$GENERATIONS/$RUNTIME_GEN/o$OBJ_SUFFIX" ||
    fail "replaced generation object differs from its copy"

# A same-size change in place is found by digest, not size.
printf 'XXXX' | dd of="$GENERATIONS/$RUNTIME_GEN/o$OBJ_SUFFIX" conv=notrunc 2>/dev/null
build same-size
expect_report same-size Built
cmp -s "$OUT/gen_app$OBJ_SUFFIX" "$GENERATIONS/$RUNTIME_GEN/o$OBJ_SUFFIX" ||
    fail "same-size damaged generation was not replaced"

# Poisoning or deleting conventional copies does not affect freshness or `run`
# execution (which executes the verified generation through a private snapshot).
printf 'POISON' > "$EXE"
build poisoned-copy
expect_report poisoned-copy Fresh
rm "$EXE"
build missing-copy
expect_report missing-copy Fresh
set +e
"$COMPILER" run --manifest-path "$PKG/typelisp.pkg" >"$WORK/run-missing.out" 2>"$WORK/run-missing.err"
got=$?
set -e
[ "$got" -eq 42 ] || fail "run with deleted conventional view exited $got, expected 42: $(cat "$WORK/run-missing.err")"

# Rebuilding while the old executable runs installs the new one; the old
# process keeps its image.
write_blocking_main 5
build blocking
HELD="$WORK/held"
mkdir -p "$HELD"
rm -f "$HELD/started" "$HELD/release"
trap 'touch "$HELD/release"' EXIT
(while [ ! -e "$HELD/release" ]; do sleep 0.1; done) | (cd "$HELD" && "$EXE") &
HELD_PID=$!
tries=0
while [ ! -e "$HELD/started" ]; do
    tries=$((tries + 1))
    [ "$tries" -le 300 ] || fail "blocking executable did not start"
    sleep 0.1
done
write_blocking_main 6
build running
touch "$HELD/release"
set +e
wait "$HELD_PID"
held=$?
set -e
trap - EXIT
expect_report running Built
[ "$held" -eq 5 ] || fail "running executable exited $held, expected 5"
cmp -s "$EXE" "$GENERATIONS/$(runtime_generation)/r$EXE_SUFFIX" ||
    fail "rebuild beside a running executable did not install the new one"
set +e
(cd "$HELD" && "$EXE" </dev/null)
got=$?
set -e
[ "$got" -eq 6 ] || fail "rebuilt executable exited $got, expected 6"

# A killed writer leaves stages and an unreferenced generation; the next
# writer removes them, and any copy set aside, under the profile lock.
mkdir "$GENERATIONS/.stage-999999-1"
printf 'partial' > "$GENERATIONS/.stage-999999-1/r"
printf 'partial' > "$RECORD.stage-999999-1"
ORPHAN=0000000000000000000000000000000000000000000000000000000000000000
mkdir "$GENERATIONS/$ORPHAN"
printf 'orphan' > "$GENERATIONS/$ORPHAN/r"
write_main 7
build changed
expect_report changed Built
expect_exit 7
[ ! -e "$GENERATIONS/.stage-999999-1" ] || fail "killed writer's generation stage survived"
[ ! -e "$RECORD.stage-999999-1" ] || fail "killed writer's record stage survived"
[ -z "$(find "$GENERATIONS" -mindepth 1 -maxdepth 1 -name '.stage-*')" ] ||
    fail "stages survived the next writer: $(ls -a "$GENERATIONS")"
NEXT_GEN=$(runtime_generation)
[ "$NEXT_GEN" != "$RUNTIME_GEN" ] || fail "changed source kept the old runtime generation"
[ "$(generation_names)" = "$NEXT_GEN" ] ||
    fail "unreferenced generations were not collected: $(generation_names)"

# Clean removes the record and the generations with the outputs.
set +e
"$COMPILER" clean --manifest-path "$PKG/typelisp.pkg" >"$WORK/clean.out" 2>"$WORK/clean.err"
code=$?
set -e
[ "$code" -eq 0 ] || fail "clean failed ($code): $(cat "$WORK/clean.err")"
[ ! -e "$RECORD" ] || fail "clean left the generation record"
[ ! -e "$GENERATIONS" ] || fail "clean left the generations directory"

echo "package generation record verification passed ($HOST_OS)"
