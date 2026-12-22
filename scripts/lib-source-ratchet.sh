#!/usr/bin/env sh

# Resolve the comparison commit without a checked-in baseline. The caller
# supplies ROOT, BASE_OVERRIDE and the source pathspecs whose dirt matters.
resolve_base_commit() {
    _rb_name=$1
    shift
    if [ ! -e "$ROOT/.git" ]; then
        echo "$_rb_name: $ROOT is not a git repository root (cannot resolve base commit)" >&2
        exit 1
    fi
    _rb_head=$(git -C "$ROOT" rev-parse --verify HEAD) || exit 1
    if [ -n "$BASE_OVERRIDE" ]; then
        RESOLVED_BASE_COMMIT=$(git -C "$ROOT" rev-parse --verify --end-of-options "$BASE_OVERRIDE^{commit}") || {
            echo "$_rb_name: invalid base revision: $BASE_OVERRIDE" >&2
            exit 1
        }
        RESOLVED_BASE_LABEL="$BASE_OVERRIDE ($RESOLVED_BASE_COMMIT)"
        return
    fi

    # A depth-two GitHub PR merge checkout need not contain origin/main.
    # Only trust the synthetic merge's first parent on the exact event SHA.
    if [ "${GITHUB_EVENT_NAME:-}" = pull_request ] && [ "$_rb_head" = "${GITHUB_SHA:-}" ] &&
       git -C "$ROOT" rev-parse --verify -q HEAD^2 >/dev/null; then
        RESOLVED_BASE_COMMIT=$(git -C "$ROOT" rev-parse --verify HEAD^1) || exit 1
        RESOLVED_BASE_LABEL="HEAD^1 ($RESOLVED_BASE_COMMIT)"
        return
    fi

    _rb_branch=${GITHUB_BASE_REF:-main}
    for _rb_ref in "origin/$_rb_branch" "$_rb_branch"; do
        if _rb_tip=$(git -C "$ROOT" rev-parse --verify -q --end-of-options "$_rb_ref^{commit}"); then
            RESOLVED_BASE_COMMIT=$(git -C "$ROOT" merge-base "$_rb_tip" "$_rb_head") || {
                echo "$_rb_name: cannot compute merge-base between $_rb_ref and HEAD (is the checkout too shallow?)" >&2
                exit 1
            }
            if [ "$RESOLVED_BASE_COMMIT" = "$_rb_head" ]; then
                _rb_dirty=$(git -C "$ROOT" status --porcelain --untracked-files=all -- "$@") || exit 1
                _rb_ref=HEAD
                if [ -z "$_rb_dirty" ]; then
                    _rb_ref=HEAD^1
                    RESOLVED_BASE_COMMIT=$(git -C "$ROOT" rev-parse --verify HEAD^1) || exit 1
                fi
            fi
            RESOLVED_BASE_LABEL="$_rb_ref ($RESOLVED_BASE_COMMIT)"
            return
        fi
    done
    echo "$_rb_name: cannot resolve git base ref${GITHUB_BASE_REF:+ for GITHUB_BASE_REF=$GITHUB_BASE_REF} (checked origin/$_rb_branch, $_rb_branch)" >&2
    exit 1
}
