#!/usr/bin/env sh
# --count reports certainly written production globals. --gate-count includes
# uncertain uses. --list prints certain class (- if none), file, name and gate
# class as TSV. --difference lists the extra production names, by owner.
set -eu
usage() {
    echo 'usage: scripts/check-compiler-global-count.sh [--base REV | --count | --gate-count | --list | --difference | --self-test]' >&2
    exit "$1"
}

BASE_OVERRIDE=${COMPILER_GLOBAL_COUNT_BASE:-}
mode=check
case ${1:-} in
    '') [ "$#" = 0 ] || usage 2 ;;
    --base) [ "$#" = 2 ] && [ -n "$2" ] || usage 2; BASE_OVERRIDE=$2; shift ;;
    --base=?*) BASE_OVERRIDE=${1#--base=} ;;
    --count|--gate-count|--list|--difference|--self-test) mode=$1 ;;
    --help|-h) usage 0 ;;
    *) usage 2 ;;
esac
[ "$#" -le 1 ] || usage 2

ROOT=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$ROOT"
. "$ROOT/scripts/lib-gate.sh"
. "$ROOT/scripts/lib-source-ratchet.sh"
gate_compiler
gate_require_compiler
mkdir -p target/exp
work=$(mktemp -d "$ROOT/target/exp/compiler-global-count.XXXXXX")
trap 'rm -rf -- "$work"' EXIT
exe=$work/count
case $(uname -s) in MINGW*|MSYS*|CYGWIN*) exe=$exe.exe ;; esac
"$COMPILER" build tools/compiler-global-count/main.tl --stdlib-root stdlib --stdlib-root src -o "$exe" >&2
ROOT=${COMPILER_GLOBAL_COUNT_ROOT:-$ROOT}

scan() (
    cd "$1"
    find src -type f -name '*.tl' > "$work/files"
    grep -q '^src/compiler_.*\.tl$' "$work/files" || fail "no compiler sources under $1/src"
    "$exe" "$work/files" > "$work/rows" || exit 1
    LC_ALL=C sort "$work/rows"
)

check() {
    resolve_base_commit check-compiler-global-count 'src/*.tl'
    echo "compiler globals: base $RESOLVED_BASE_LABEL"
    git -C "$ROOT" archive --format=tar "$RESOLVED_BASE_COMMIT" -- src > "$work/base.tar"
    mkdir -p "$work/base"
    tar -xf "$work/base.tar" -C "$work/base"
    scan "$work/base" > "$work/before"
    scan "$ROOT" > "$work/after"
    awk -F '\t' '
        function tally(metric, kind) {
            if (kind == "test" && $2 ~ /_tests\.tl$/) kind = "fixture"
            total[metric,kind]++
        }
        function report(metric) {
            printf "compiler globals %s: %d production, %d test-only (+%d in test files), %d profile, %d stress\n",
                metric, total[metric,"prod"], total[metric,"test"], total[metric,"fixture"],
                total[metric,"profile"], total[metric,"stress"]
        }
        FILENAME == ARGV[1] { if ($4 == "prod") before[$2]++; next }
        $4 == "prod" { after[$2]++ }
        { tally("certainly written", $1); tally("counted by the gate", $4) }
        END {
            report("certainly written")
            report("counted by the gate")
            for (file in after) if (after[file] > before[file]) {
                printf "%s: %d counted globals exceed base %d\n", file, after[file], before[file]
                failed = 1
            }
            exit failed
        }
    ' "$work/before" "$work/after"
}

fixture_commit() {
    git -c user.name=test -c user.email=test@example.com -c commit.gpgsign=false commit -qm "$1"
}

self_test() {
    unset GITHUB_BASE_REF GITHUB_EVENT_NAME GITHUB_SHA
    BASE_OVERRIDE=
    ROOT=$work/repo
    git init -q -b main "$ROOT"
    mkdir "$ROOT/src"
    # Check direct writes, patterns and ordinary calls with the same compiler.
    cat > "$ROOT/src/compiler_writes.tl" <<'EOF'
(import stdlib.core_macros as core)
(defstruct Pair (field i64) (other i64))
(defstruct Row (pair Pair))
(define local : i64 0)
(define field : i64 0)
(define other : i64 0)
(define pair : i64 0)
(define untouched : i64 0)
(define argument : i64 0)
(define forwarded : (Array i64 1) (array 0))
(define a : (Array i64 1) (array 0))
(define b : (__tl_dyn-array i64) (__tl_make-array i64 0))
(define c : (Array i64 1) (array 0))
(define items : (__tl_dyn-array i64) (__tl_make-array i64 1))
(define live : (__tl_dyn-array bool) (__tl_make-array bool 1))
(define left : (Box i64) (box 0))
(define right : (Box i64) (box 0))
(define inc : i64 0)
(define dec : i64 0)
(define (take! [x : i64]) : i64 x)
(define (define [arg : (Array i64 1)]) (set! (array-ref arg 0) 1))
(define (swap! [x : i64] [y : i64]) : i64 (+ x y))
(define (*= [x : i64] [y : i64]) : i64 (* x y))
(define (main) : i64
  (__tl_array-set! a untouched 1)
  (__tl_array-push! b untouched)
  (set! (__tl_array-ref c 0) 1)
  (__tl_array-take! items live untouched)
  (set! (__tl_box-get left) 2)
  (set! (__tl_box-take right) 3)
  (core.+= inc 1)
  (-= dec 1)
  (match (Pair 1 4)
    [(fields [local field] other) (set! local 2) (set! field 3) (set! other 4)])
  (match (Row (Pair 1 4))
    [(fields [(Pair local _) pair]) (set! local 2) (set! pair 3)])
  (take! untouched)
  (take! argument)
  (define forwarded)
  (swap! untouched other)
  (*= untouched 2))
EOF
    "$COMPILER" check "$ROOT/src/compiler_writes.tl" --stdlib-root stdlib
    cat > "$ROOT/src/helper.tl" <<'EOF'
(defmacro (take! [slot : Expr]) : Expr
  `(set! ,slot 1))
EOF
    cat > "$ROOT/src/compiler_views.tl" <<'EOF'
(import stdlib.byte_buf)
(import helper.take!)
(import helper.take! as turn)
(define taken : i64 0)
(define renamed : i64 0)
(define invented : i64 0)
(define slots : (Array i64 1) (array 0))
(define bytes-owned : (__tl_dyn-array u8) (__tl_make-array u8 1))
(define whole : (Array i64 1) (array 0))
(define read-only : i64 0)
(define never-used : i64 0)
(define (poke [s : (&mut (Slice i64))])
  (set! (array-ref s 0) 1))
(defmacro (moonbeam [x : Expr]) : Expr
  `(turn ,x))
(define (main) : i64
  (take! taken)
  (turn renamed)
  (moonbeam invented)
  (poke (slice-mut-view slots 0 1))
  (let [view (__tl_bytes-mut-view bytes-owned 0 1)]
    (byte_buf.bytes-set! view 0 (cast 1 : u8)))
  (let [view (slice-mut-view whole 0 1)]
    [halves (slice-split-at-mut view 1)]
    (poke (tuple-ref halves 0)))
  (+ read-only 1))
EOF
    "$COMPILER" check "$ROOT/src/compiler_views.tl" --stdlib-root stdlib
    cd "$ROOT"
    cat > src/compiler_a.tl <<'EOF'
(define a : i64 0)
(define b : (Array i64 1) (array 0))
(define c : Pair (Pair 0 0))
(define d : i64 0)
(define e : i64 0)
(define f : i64 0)
(define g : i64 0)
(define h : i64 0)
(define i : i64 0)
(define j : Pair (Pair 0 0))
(define unused : i64 0)
(define shadow : i64 0)
(define address : i64 0)
(define (uncalled [shadow : i64])
  (set! shadow 1)
  (let [a 0] (set! a 2))
  (set!
    a 1)
  (set! (array-ref
    b 0) 2)
  (&mut c.x)
  (+= d 1) (replace! e 1) (swap! f g) (take! h)
  (-= unused 1)
  (ptr-addr-of address)
  (let [unused 0] (set! unused 3))
  (match x [(Some unused) (set! unused 1)])
  (for [unused xs] (set! unused 1))
  (lambda ([unused : i64]) (set! unused 1))
  "; \" (set! unused 3)") ; (set! unused 4)
(defmacro (swap! [a : Expr] [b : Expr]) : Expr
  `(let [old ,a] (set! ,a ,b) (set! ,b old)))
(defmacro (take! [slot : Expr]) : Expr
  `(let [old ,slot] (set! ,slot 0) old))
(defmacro (-= [a : Expr] [b : Expr]) : Expr
  `(- ,a ,b))
(defmacro (store [value : Expr] [slot : Expr] [other : Expr]) : Expr
  `(begin (set! ,slot ,value) (+= ,other 1)))
(define only : i64 0)
(define (setter) (set! only 1))
(define inline : i64 0)
(cfg test (define t : i64 0))
(test "inline" (set! inline 1))
(cfg test (define (helper) (set! t 1)))
(cfg compile-profile (define p : i64 0))
(cfg (all other route-stress) (define s : i64 0))
(define (extra) (cfg compile-profile (set! p 1)) (cfg route-stress (set! s 1)))
EOF
    echo '(define x : i64 0) (define y : (Array i64 1) (array 0))' > src/compiler_b.tl
    echo '(import compiler_a) (define (test-it) (compiler_a.setter))' > src/caller_tests.tl
    cat > src/caller.tl <<'EOF'
(cfg linux (import compiler_a as m))
(define (caller) (m.store m.unused m.i m.j.x))
EOF
    scan . > "$work/got"
    tr '\t' ' ' < "$work/got" > "$work/actual"
    {
        for name in address unused; do echo "- src/compiler_a.tl $name prod"; done
        for name in bytes-owned invented slots whole; do echo "- src/compiler_views.tl $name prod"; done
        for name in argument forwarded other untouched; do echo "- src/compiler_writes.tl $name prod"; done
        for name in a b c d e f g h i j; do echo "prod src/compiler_a.tl $name prod"; done
        for name in renamed taken; do echo "prod src/compiler_views.tl $name prod"; done
        for name in a b c dec field inc items left live pair right; do echo "prod src/compiler_writes.tl $name prod"; done
        echo 'profile src/compiler_a.tl p profile'
        echo 'stress src/compiler_a.tl s stress'
        echo 'test src/compiler_a.tl inline test'
        echo 'test src/compiler_a.tl only prod'
        echo 'test src/compiler_a.tl t test'
    } > "$work/expected"
    diff -u "$work/expected" "$work/actual"
    git add src
    fixture_commit base
    git branch feature
    echo '(import compiler_b.x as z) (define (caller) (unfamiliar z))' > src/caller.tl
    echo '(define y : i64 0) (define (write) (set! y 1))' > src/compiler_new.tl
    git add src
    fixture_commit upstream
    git checkout -q feature
    echo '(define (extra) (compiler_a.setter))' >> src/caller_tests.tl
    git add src
    fixture_commit feature
    # The upstream tip matches the new totals, the fork point does not.
    git restore --source=main -- src/caller.tl src/compiler_new.tl
    if (check) > "$work/log" 2>&1; then fail 'accepted per-file growth at a flat total'; fi
    grep -q 'compiler_b.tl: 1 counted globals exceed base 0' "$work/log"
    grep -q 'compiler_new.tl: 1 counted globals exceed base 0' "$work/log"
    BASE_OVERRIDE=main
    check > "$work/log"
    echo '(import compiler_b.*) (define (again) (opaque (array-ref y 0)))' > src/another.tl
    if (check) > "$work/log" 2>&1; then fail 'accepted unknown use through wildcard import'; fi
    grep -q 'compiler_b.tl: 2 counted globals exceed base 1' "$work/log"
    # Neither a local shadow nor the last cfg alias may hide the other owner.
    echo '(define y : (Array i64 1) (array 0))' > src/compiler_c.tl
    cat > src/another.tl <<'EOF'
(cfg linux (import compiler_b as data))
(cfg windows (import compiler_c as data))
(define (caller) (let [data 0] (opaque data)) (opaque data.y))
EOF
    if (check) > "$work/log" 2>&1; then fail 'accepted alternative imports'; fi
    grep -q 'compiler_b.tl: 2 counted globals exceed base 1' "$work/log"
    grep -q 'compiler_c.tl: 1 counted globals exceed base 0' "$work/log"
    echo '(' >> src/caller.tl
    if scan . > "$work/log" 2>&1; then fail 'accepted unreadable form'; fi
    echo 'check-compiler-global-count: self-test passed'
}

case $mode in
    --self-test) self_test ;;
    --list) scan "$ROOT" ;;
    --count|--gate-count|--difference)
        scan "$ROOT" > "$work/current"
        case $mode in
            --count) awk '$1 == "prod" { n++ } END { print n+0 }' "$work/current" ;;
            --gate-count) awk '$4 == "prod" { n++ } END { print n+0 }' "$work/current" ;;
            --difference) awk -F '\t' '$4 == "prod" && $1 != "prod" { print $2 "\t" $3 }' "$work/current" ;;
        esac ;;
    check) check ;;
esac
