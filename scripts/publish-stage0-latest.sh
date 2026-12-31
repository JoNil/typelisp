#!/usr/bin/env sh
set -eu

# publish-stage0-latest.sh - stage and promote the mutable stage0 release.
#
# GitHub's high-level release creation uploads through a draft and then
# publishes it. Recreating stage0-latest through that composite command can
# leave a successfully verified release draft again after the command returns.
# Build the complete candidate under a private temporary tag instead. Only
# after every asset is uploaded and the candidate is rechecked do we remove the
# old release and publish the prepared release with one explicit REST PATCH.
# Publishers must be serialized (the workflow uses stage0-bootstrap concurrency).
#
# The alias only moves forward along main. A candidate is promoted
# while its commit is still on main and newer than the stable tag, or resumes
# a same-commit cutover before a matching release exists. Main may advance
# during preparation; requiring exact equality would starve publication.
# Matching release targets, older candidates, and candidates no longer on main
# leave the alias untouched.

usage() {
    cat <<'EOF'
usage:
  scripts/publish-stage0-latest.sh REPO EXPECTED_SHA CANDIDATE_TAG NOTES_FILE ASSET...

The live mode requires authenticated `gh`, `curl`, and `jq`. CANDIDATE_TAG must
be unique to the workflow run/attempt. ASSET paths must have distinct portable
base names. The final public tag is always stage0-latest. Exit 3 means the
candidate was not promoted (it is no longer on main, or stage0-latest already
targets it or a newer commit) and the caller should skip final-SHA
verification.
EOF
}

fail() {
    echo "[stage0-publish] $*" >&2
    return 1
}

RELEASE_RECORD_JQ='[ (.id | tostring), (.draft | tostring), .tag_name, .target_commitish, (.published_at // ""), .upload_url ] | join("|")'
FINAL_TAG=stage0-latest
STAGE0_API_NOT_FOUND=44
STAGE0_API_RETRYABLE=45
STAGE0_MAX_RETRY_AFTER=60
STAGE0_PROMOTE_RETRY_AFTER_FILE=
CANDIDATE_ID=
CUTOVER_STARTED=0

validate_release_record() {
    record=$1
    expected_id=$2
    expected_draft=$3
    expected_tag=$4
    expected_sha=$5
    require_published=$6

    IFS='|' read -r record_id draft tag target published_at upload_url <<EOF
$record
EOF
    case "$record_id" in
        "" | *[!0-9]*)
            fail "release record has invalid id: $record_id"
            return 1
            ;;
    esac
    if [ -n "$expected_id" ] && [ "$record_id" != "$expected_id" ]; then
        fail "release record id $record_id, expected $expected_id"
        return 1
    fi
    if [ "$draft" != "$expected_draft" ]; then
        fail "release $record_id has draft=$draft, expected $expected_draft"
        return 1
    fi
    if [ "$tag" != "$expected_tag" ]; then
        fail "release $record_id has tag $tag, expected $expected_tag"
        return 1
    fi
    if [ "$target" != "$expected_sha" ]; then
        fail "release $record_id targets $target, expected $expected_sha"
        return 1
    fi
    if [ "$require_published" = 1 ] && [ -z "$published_at" ]; then
        fail "release $record_id is public but has no published_at timestamp"
        return 1
    fi
    if [ "$require_published" = 0 ] && [ -z "$upload_url" ]; then
        fail "draft release $record_id has no upload URL"
        return 1
    fi
}

validate_candidate_assets() {
    records=$1
    expected_names=$2
    actual_names=

    while IFS='|' read -r asset_name asset_state asset_size; do
        [ -n "$asset_name" ] || continue
        if [ "$asset_state" != uploaded ]; then
            fail "candidate asset $asset_name has state=$asset_state"
            return 1
        fi
        case "$asset_size" in
            "" | *[!0-9]* | 0)
                fail "candidate asset $asset_name has invalid size=$asset_size"
                return 1
                ;;
        esac
        if [ -z "$actual_names" ]; then
            actual_names=$asset_name
        else
            actual_names="$actual_names
$asset_name"
        fi
    done <<EOF
$records
EOF

    actual_names=$(printf '%s\n' "$actual_names" | LC_ALL=C sort)
    if [ "$actual_names" != "$expected_names" ]; then
        echo "[stage0-publish] candidate asset set mismatch" >&2
        echo "[stage0-publish] expected:" >&2
        printf '%s\n' "$expected_names" | sed 's/^/  /' >&2
        echo "[stage0-publish] actual:" >&2
        printf '%s\n' "$actual_names" | sed 's/^/  /' >&2
        return 1
    fi
}

select_single_optional_release() {
    releases=$1
    tag=$2
    count=0
    if [ -n "$releases" ]; then
        count=$(printf '%s\n' "$releases" | wc -l | tr -d ' ')
    fi
    if [ "$count" -gt 1 ]; then
        fail "multiple releases found for tag $tag: $releases"
        return 1
    fi
    printf '%s\n' "$releases"
}

stage0_clamp_retry_seconds() {
    _crs_raw=$1
    case "$_crs_raw" in '' | *[!0-9]*) return 0 ;; esac
    _crs_val=$(printf '%s\n' "$_crs_raw" | awk '{printf "%d\n", $1 + 0}')
    if [ "$_crs_val" -gt "$STAGE0_MAX_RETRY_AFTER" ]; then
        printf '%s\n' "$STAGE0_MAX_RETRY_AFTER"
    else
        printf '%s\n' "$_crs_val"
    fi
}

stage0_parse_retry_after_value() {
    _prav_raw=$1
    [ -n "$_prav_raw" ] || return 0
    case "$_prav_raw" in
        *[!0-9]*)
            _prav_target=$(date -u -d "$_prav_raw" +%s 2>/dev/null || true)
            _prav_now=$(date -u +%s 2>/dev/null || true)
            case "$_prav_target" in '' | *[!0-9]*) return 0 ;; esac
            case "$_prav_now" in '' | *[!0-9]*) return 0 ;; esac
            _prav_diff=$((_prav_target - _prav_now))
            if [ "$_prav_diff" -le 0 ]; then
                printf '0\n'
            else
                stage0_clamp_retry_seconds "$_prav_diff"
            fi
            ;;
        *)
            stage0_clamp_retry_seconds "$_prav_raw"
            ;;
    esac
}

stage0_extract_header_hint() {
    _ehh_err=$1
    _ehh_out=$2
    _ehh_ra=$(awk '
        {
            line = $0
            sub(/\r$/, "", line)
            lower = tolower(line)
            if (lower ~ /^[[:space:]]*retry-after[[:space:]]*:/) {
                sub(/^[^:]*:[[:space:]]*/, "", line)
                sub(/[[:space:]]+$/, "", line)
                val = line
            }
        }
        END { if (val != "") print val }
    ' "$_ehh_err" "$_ehh_out" 2>/dev/null || true)
    if [ -n "$_ehh_ra" ]; then
        stage0_parse_retry_after_value "$_ehh_ra"
        return 0
    fi
    _ehh_reset=$(awk '
        {
            line = $0
            sub(/\r$/, "", line)
            lower = tolower(line)
            if (lower ~ /^[[:space:]]*x-ratelimit-reset[[:space:]]*:/) {
                sub(/^[^:]*:[[:space:]]*/, "", line)
                sub(/[[:space:]]+$/, "", line)
                val = line
            }
        }
        END { if (val != "") print val }
    ' "$_ehh_err" "$_ehh_out" 2>/dev/null || true)
    case "$_ehh_reset" in
        '' | *[!0-9]*) ;;
        *)
            _ehh_now=$(date -u +%s 2>/dev/null || true)
            case "$_ehh_now" in '' | *[!0-9]*) return 0 ;; esac
            _ehh_epoch=$(printf '%s\n' "$_ehh_reset" | awk '{printf "%d\n", $1 + 0}')
            _ehh_diff=$((_ehh_epoch - _ehh_now))
            if [ "$_ehh_diff" -gt 0 ]; then
                stage0_clamp_retry_seconds "$_ehh_diff"
            fi
            ;;
    esac
}

stage0_is_retryable_gh_error() {
    _irge_err=$1
    _irge_out=$2
    if grep -Eq '^gh: (.* \(HTTP 429\)|HTTP 429)$' "$_irge_err"; then
        return 0
    fi
    if grep -Eq '^gh: (.* \(HTTP 403\)|HTTP 403)$' "$_irge_err"; then
        if grep -Eiq \
            'secondary rate limit|rate limit exceeded|api rate limit|abuse detection|retry-after:|x-ratelimit-remaining:[[:space:]]*0|too many requests|try again later|please wait a few minutes|temporarily unavailable' \
            "$_irge_err" "$_irge_out" 2>/dev/null; then
            return 0
        fi
        return 1
    fi
    if grep -Eq '^gh: (.* \(HTTP 408\)|HTTP 408)$' "$_irge_err"; then
        return 0
    fi
    if grep -Eq '^gh: (.* \(HTTP 4[0-9]{2}\)|HTTP 4[0-9]{2})$' "$_irge_err"; then
        return 1
    fi
    if ! LC_ALL=C grep -q '[^[:space:]]' "$_irge_err" 2>/dev/null; then
        return 0
    fi
    if grep -Eiq 'unexpected end of JSON input|parse error|empty GitHub API reply' \
        "$_irge_err" "$_irge_out" 2>/dev/null; then
        return 0
    fi
    # Retry only recognized transport failures when no HTTP error is given.
    api_transport='connection reset by peer|connection refused|i/o timeout|TLS handshake timeout|timeout awaiting response headers|context deadline exceeded|temporary failure in name resolution'
    grep -Eq \
        -e '^gh: (.* \(HTTP 5[0-9]{2}\)|HTTP 5[0-9]{2})$' \
        -e '^(gh: )?(Get|Post|Patch|Delete) "https?://[^"]+": (EOF$|unexpected EOF$|.*('"$api_transport"'))' \
        "$_irge_err"
}

# Buffer each response so a failed attempt (including a partial paginated
# result) cannot reach the caller. Only ref probes may treat a 404 as absence.
stage0_api() (
    api_allow_not_found=false
    api_reconcile=
    api_attempts=3
    api_return_retryable=false
    api_retry_after_file=
    api_expect_output=false
    while [ "$#" -gt 0 ]; do
        case "$1" in
            --allow-not-found) api_allow_not_found=true; shift ;;
            --reconcile) api_reconcile=$2; shift 2 ;;
            --attempts) api_attempts=$2; shift 2 ;;
            --return-retryable) api_return_retryable=true; shift ;;
            --retry-after-file) api_retry_after_file=$2; shift 2 ;;
            --expect-output) api_expect_output=true; shift ;;
            *) break ;;
        esac
    done
    api_endpoint=$1
    api_tmp=$(mktemp -d "${TMPDIR:-/tmp}/stage0-api.XXXXXX") || return 1
    trap 'rm -rf "$api_tmp"' 0
    api_attempt=1
    api_delay=2
    while :; do
        api_rc=0
        gh api "$@" >"$api_tmp/out" 2>"$api_tmp/err" || api_rc=$?
        if [ "$api_rc" -eq 0 ]; then
            if [ "$api_expect_output" != true ] ||
                LC_ALL=C grep -q '[^[:space:]]' "$api_tmp/out" 2>/dev/null; then
                cat "$api_tmp/err" >&2
                cat "$api_tmp/out"
                return $?
            fi
            echo "[stage0-publish] gh api $api_endpoint returned an empty reply (attempt $api_attempt/$api_attempts)" >&2
            if [ -s "$api_tmp/err" ]; then
                tail -n 20 "$api_tmp/err" | sed 's/^/[stage0-publish]   /' >&2
            fi
        else
            if [ "$api_allow_not_found" = true ] &&
                grep -Eq '^gh: (.* \(HTTP 404\)|HTTP 404)$' "$api_tmp/err"; then
                return "$STAGE0_API_NOT_FOUND"
            fi

            echo "[stage0-publish] gh api $api_endpoint failed (attempt $api_attempt/$api_attempts)" >&2
            if [ -s "$api_tmp/err" ]; then
                tail -n 20 "$api_tmp/err" | sed 's/^/[stage0-publish]   /' >&2
            fi
            if ! stage0_is_retryable_gh_error "$api_tmp/err" "$api_tmp/out"; then
                return 1
            fi
        fi
        api_hint=$(stage0_extract_header_hint "$api_tmp/err" "$api_tmp/out")
        if [ -n "$api_retry_after_file" ]; then
            printf '%s\n' "$api_hint" > "$api_retry_after_file"
        fi
        if [ "$api_attempt" -lt "$api_attempts" ]; then
            api_wait=$api_delay
            case "$api_hint" in
                '' | *[!0-9]*) ;;
                *)
                    if [ "$api_hint" -gt "$api_wait" ]; then
                        api_wait=$api_hint
                    fi
                    ;;
            esac
            echo "[stage0-publish] waiting ${api_wait}s before retrying gh api $api_endpoint" >&2
            sleep "$api_wait" || return 1
        fi
        # An ambiguous write may have succeeded, even on the last attempt.
        # A failed lookup must stop the retry because absence is unconfirmed.
        if [ -n "$api_reconcile" ]; then
            api_recovered=$("$api_reconcile") || return 1
            if [ -n "$api_recovered" ]; then
                printf '%s\n' "$api_recovered"
                return $?
            fi
        fi
        if [ "$api_attempt" -ge "$api_attempts" ]; then
            if [ "$api_return_retryable" = true ]; then
                return "$STAGE0_API_RETRYABLE"
            fi
            return 1
        fi
        api_attempt=$((api_attempt + 1))
        api_delay=$((api_delay * 2))
        [ "$api_delay" -le 30 ] || api_delay=30
    done
)

# Live API adapters. The self-test replaces some of these with deterministic
# fixtures and exercises the same orchestration below.
current_main_sha() {
    stage0_api --expect-output "repos/$REPO/git/ref/heads/main" --jq '.object.sha'
}

# GitHub's compare status of HEAD relative to BASE: ahead (BASE is an ancestor
# of HEAD), identical, behind, or diverged.
commit_relation() {
    stage0_api --expect-output "repos/$1/compare/$2...$3" --jq '.status'
}

validate_alias_sha() {
    case "$1" in
        "" | *[!0-9a-f]*)
            fail "invalid $FINAL_TAG object SHA: $1"
            return 1
            ;;
    esac
    [ "${#1}" -eq 40 ] || fail "invalid $FINAL_TAG object SHA length: $1"
}

# The Git tag remains authoritative when its release is draft or missing.
# The public releases/tags endpoint hides drafts and cannot prove absence.
current_latest_target_sha() {
    if latest_ref=$(stage0_api --expect-output --allow-not-found "repos/$REPO/git/ref/tags/$FINAL_TAG" \
        --jq '[.object.type, .object.sha] | join("|")'); then
        IFS='|' read -r latest_kind latest_sha <<EOF
$latest_ref
EOF
        validate_alias_sha "$latest_sha" || return 1
        case "$latest_kind" in
            commit) ;;
            tag)
                # Resolve the explicit tag, including nested annotated tags;
                # a same-named branch must not become the comparison base.
                latest_sha=$(stage0_api --expect-output "repos/$REPO/commits/refs%2Ftags%2F$FINAL_TAG" \
                    --jq '.sha') || return 1
                validate_alias_sha "$latest_sha" || return 1
                ;;
            *) fail "unexpected $FINAL_TAG ref object type: $latest_kind"; return 1 ;;
        esac
        printf '%s\n' "$latest_sha"
        return 0
    elif [ "$?" -eq "$STAGE0_API_NOT_FOUND" ]; then
        return 0
    fi
    fail "cannot inspect the current $FINAL_TAG Git ref"
}

find_candidate_draft() {
    candidate_drafts=$(stage0_api "repos/$REPO/releases?per_page=100" --paginate \
        --jq ".[] | select(.draft and .tag_name == \"$CANDIDATE_TAG\") | $RELEASE_RECORD_JQ") || return 1
    select_single_optional_release "$candidate_drafts" "$CANDIDATE_TAG"
}

create_candidate_release() {
    notes=$(cat "$NOTES_FILE") || return 1
    stage0_api --expect-output --reconcile find_candidate_draft "repos/$REPO/releases" --method POST \
        -f tag_name="$CANDIDATE_TAG" \
        -f target_commitish="$EXPECTED_SHA" \
        -f name="Stage0 latest candidate" \
        -f body="$notes" \
        -F draft=true \
        -F prerelease=false \
        --jq "$RELEASE_RECORD_JQ"
}

upload_candidate_asset() (
    upload_base=$1
    asset_path=$2
    asset_name=$3
    api_token=${GH_TOKEN:-${GITHUB_TOKEN:-}}
    [ -n "$api_token" ] || {
        fail "GH_TOKEN or GITHUB_TOKEN is required for asset upload"
        return 1
    }
    upload_tmp=$(mktemp -d "${TMPDIR:-/tmp}/stage0-upload.XXXXXX") || return 1
    trap 'rm -rf "$upload_tmp"' 0
    upload_attempt=1
    upload_attempts=3
    upload_delay=2
    while :; do
        : > "$upload_tmp/headers"
        : > "$upload_tmp/body"
        : > "$upload_tmp/err"
        upload_rc=0
        upload_code=$(curl --show-error --silent \
            -D "$upload_tmp/headers" \
            -w '%{http_code}' \
            -X POST \
            -H "Accept: application/vnd.github+json" \
            -H "Authorization: Bearer $api_token" \
            -H "X-GitHub-Api-Version: 2022-11-28" \
            -H "Content-Type: application/octet-stream" \
            --data-binary "@$asset_path" \
            -o "$upload_tmp/body" \
            "$upload_base?name=$asset_name" 2>"$upload_tmp/err") || upload_rc=$?
        upload_code=$(printf '%s' "$upload_code" | tr -d '\r\n')
        if [ "$upload_rc" -eq 0 ]; then
            case "$upload_code" in
                2[0-9][0-9])
                    return 0
                    ;;
            esac
        fi
        echo "[stage0-publish] upload of $asset_name failed (HTTP ${upload_code:-000}, curl exit $upload_rc, attempt $upload_attempt/$upload_attempts)" >&2
        if [ "$upload_rc" -ne 0 ] && [ -s "$upload_tmp/err" ]; then
            head -c 512 "$upload_tmp/err" | sed 's/^/[stage0-publish]   /' >&2
            printf '\n' >&2
        fi
        if [ -s "$upload_tmp/body" ]; then
            head -c 512 "$upload_tmp/body" | sed 's/^/[stage0-publish]   /' >&2
            printf '\n' >&2
        fi
        upload_retryable=0
        case "$upload_code" in
            408 | 429 | 5[0-9][0-9]) upload_retryable=1 ;;
            403)
                if grep -Eiq \
                    'secondary rate limit|rate limit exceeded|api rate limit|abuse detection|retry-after:|x-ratelimit-remaining:[[:space:]]*0|too many requests|try again later|please wait a few minutes|temporarily unavailable' \
                    "$upload_tmp/headers" "$upload_tmp/body" 2>/dev/null; then
                    upload_retryable=1
                fi
                ;;
            '' | 000)
                [ "$upload_rc" -eq 0 ] || upload_retryable=1
                ;;
        esac
        if [ "$upload_retryable" -ne 1 ] || [ "$upload_attempt" -ge "$upload_attempts" ]; then
            return 1
        fi
        upload_hint=$(stage0_extract_header_hint "$upload_tmp/headers" "$upload_tmp/body")
        upload_wait=$upload_delay
        case "$upload_hint" in
            '' | *[!0-9]*) ;;
            *) [ "$upload_hint" -le "$upload_wait" ] || upload_wait=$upload_hint ;;
        esac
        echo "[stage0-publish] waiting ${upload_wait}s before retrying upload of $asset_name" >&2
        sleep "$upload_wait" || return 1
        upload_attempt=$((upload_attempt + 1))
        upload_delay=$((upload_delay * 2))
    done
)

candidate_asset_records() {
    records=$(stage0_api --expect-output "repos/$REPO/releases/$CANDIDATE_ID" \
        --jq '.assets[] | [ .name, .state, (.size | tostring) ] | join("|")') || return 1
    printf '%s\n' "$records" | LC_ALL=C sort
}

release_ids_for_tag() {
    stage0_api "repos/$REPO/releases?per_page=100" --paginate \
        --jq ".[] | select(.tag_name == \"$FINAL_TAG\") | .id"
}

delete_release() {
    release_id=$1
    case "$release_id" in
        "" | *[!0-9]*)
            fail "refusing to delete invalid release id: $release_id"
            return 1
            ;;
    esac
    stage0_api "repos/$REPO/releases/$release_id" --method DELETE --silent
}

delete_tag_if_exists() {
    tag_name=$1
    case "$tag_name" in
        "" | *[!A-Za-z0-9._-]*)
            fail "refusing to delete invalid tag: $tag_name"
            return 1
            ;;
    esac
    if stage0_api --allow-not-found "repos/$REPO/git/ref/tags/$tag_name" --silent; then
        stage0_api "repos/$REPO/git/refs/tags/$tag_name" --method DELETE --silent
        return $?
    elif [ "$?" -eq "$STAGE0_API_NOT_FOUND" ]; then
        return 0
    fi
    fail "cannot inspect existing tag $tag_name"
}

move_final_tag() {
    # Never delete the stable tag: GitHub can process its deletion after the
    # replacement is public and draft whichever release now holds that tag.
    if stage0_api --allow-not-found "repos/$REPO/git/ref/tags/$FINAL_TAG" --silent; then
        stage0_api "repos/$REPO/git/refs/tags/$FINAL_TAG" --method PATCH \
            -f sha="$EXPECTED_SHA" -F force=true --silent || return $?
        echo "[stage0-publish] moved tag $FINAL_TAG to $EXPECTED_SHA"
        return 0
    elif [ "$?" -eq "$STAGE0_API_NOT_FOUND" ]; then
        stage0_api "repos/$REPO/git/refs" --method POST \
            -f ref="refs/tags/$FINAL_TAG" -f sha="$EXPECTED_SHA" --silent || return $?
        echo "[stage0-publish] created tag $FINAL_TAG at $EXPECTED_SHA"
        return 0
    fi
    fail "cannot move $FINAL_TAG to $EXPECTED_SHA; previous release retained"
}

delete_candidate_tag() {
    delete_tag_if_exists "$CANDIDATE_TAG"
}

promote_candidate_release() {
    notes=$(cat "$NOTES_FILE") || return 1
    if [ -n "$STAGE0_PROMOTE_RETRY_AFTER_FILE" ]; then
        stage0_api --expect-output --attempts 1 --return-retryable --retry-after-file "$STAGE0_PROMOTE_RETRY_AFTER_FILE" \
            "repos/$REPO/releases/$CANDIDATE_ID" --method PATCH \
            -f tag_name="$FINAL_TAG" \
            -f target_commitish="$EXPECTED_SHA" \
            -f name="Stage0 latest" \
            -f body="$notes" \
            -F draft=false \
            -F prerelease=false \
            --jq "$RELEASE_RECORD_JQ"
    else
        stage0_api --expect-output --attempts 1 --return-retryable \
            "repos/$REPO/releases/$CANDIDATE_ID" --method PATCH \
            -f tag_name="$FINAL_TAG" \
            -f target_commitish="$EXPECTED_SHA" \
            -f name="Stage0 latest" \
            -f body="$notes" \
            -F draft=false \
            -F prerelease=false \
            --jq "$RELEASE_RECORD_JQ"
    fi
}

cleanup_candidate() {
    if [ -n "$CANDIDATE_ID" ] && [ "$CUTOVER_STARTED" -eq 0 ]; then
        echo "[stage0-publish] removing unpromoted candidate release $CANDIDATE_ID" >&2
        delete_release "$CANDIDATE_ID" || true
        delete_candidate_tag || true
        CANDIDATE_ID=
    fi
}

# Both checks return 0 (yes), 1 (no) or 2 (the API could not answer). An
# unanswerable check fails the run rather than silently skipping promotion.
known_relation() {
    case "$1" in
        ahead | identical | behind | diverged) return 0 ;;
    esac
    fail "unexpected compare status: ${1:-<empty>}"
}

# Whether main still contains the candidate commit (main may be ahead).
candidate_on_main() {
    main_sha=$1
    [ -n "$main_sha" ] || {
        fail "cannot resolve main"
        return 2
    }
    [ "$main_sha" != "$EXPECTED_SHA" ] || return 0
    relation=$(commit_relation "$REPO" "$EXPECTED_SHA" "$main_sha") || return 2
    known_relation "$relation" || return 2
    case "$relation" in
        ahead | identical) return 0 ;;
    esac
    return 1
}

# Whether the candidate advances publication: there is no alias, it is off
# main, the candidate is newer, or its earlier tag move needs a release.
# The final checkpoint supplies its already-discovered predecessor ID so no
# paginated release discovery widens the final guarded mutation window.
candidate_newer_than_latest() {
    latest_target=$(current_latest_target_sha) || return 2
    [ -n "$latest_target" ] || return 0
    if [ "$latest_target" = "$EXPECTED_SHA" ]; then
        # Moving the ref precedes release replacement. A failed cutover can
        # therefore leave this ref ahead of the release, or without a release.
        # Finish that publication without replacing a matching/newer release.
        if [ "$#" -eq 0 ]; then
            recovery_ids=$(release_ids_for_tag) || return 2
            recovery_id=$(select_single_optional_release "$recovery_ids" "$FINAL_TAG") || return 2
        else
            recovery_id=$1
        fi
        [ -n "$recovery_id" ] || return 0
        latest_target=$(stage0_api --expect-output "repos/$REPO/releases/$recovery_id" \
            --jq '.target_commitish') || return 2
        validate_alias_sha "$latest_target" || return 2
        [ "$latest_target" != "$EXPECTED_SHA" ] || return 1
    fi
    relation=$(commit_relation "$REPO" "$latest_target" "$EXPECTED_SHA") || return 2
    known_relation "$relation" || return 2
    case "$relation" in
        ahead | diverged) return 0 ;;
    esac
    return 1
}

publish_latest() {
    # Validate every operator-controlled setting before creating a candidate,
    # and especially before replacing the stable release. A configuration
    # error must be a no-mutation failure rather than opening a cutover gap.
    attempts=${TYPELISP_STAGE0_PROMOTE_ATTEMPTS:-4}
    delay=${TYPELISP_STAGE0_PROMOTE_DELAY:-2}
    case "$attempts" in
        "" | 0* | *[!0-9]*)
            fail "TYPELISP_STAGE0_PROMOTE_ATTEMPTS must be a positive integer"
            return 1
            ;;
    esac
    case "$delay" in
        "" | *[!0-9]* | 0?*)
            fail "TYPELISP_STAGE0_PROMOTE_DELAY must be a non-negative integer"
            return 1
            ;;
    esac

    expected_names=
    for asset_path do
        [ -s "$asset_path" ] || {
            fail "candidate asset is missing or empty: $asset_path"
            return 1
        }
        asset_name=$(basename "$asset_path")
        case "$asset_name" in
            "" | *[!A-Za-z0-9._-]*)
                fail "candidate asset has non-portable name: $asset_name"
                return 1
                ;;
        esac
        if [ -z "$expected_names" ]; then
            expected_names=$asset_name
        else
            expected_names="$expected_names
$asset_name"
        fi
    done
    expected_names=$(printf '%s\n' "$expected_names" | LC_ALL=C sort)
    unique_count=$(printf '%s\n' "$expected_names" | LC_ALL=C uniq | wc -l | tr -d ' ')
    total_count=$(printf '%s\n' "$expected_names" | wc -l | tr -d ' ')
    if [ "$unique_count" -ne "$total_count" ]; then
        fail "candidate asset base names must be unique"
        return 1
    fi

    latest_main=$(current_main_sha) || return 1
    candidate_on_main "$latest_main" && on_main_status=0 || on_main_status=$?
    if [ "$on_main_status" -eq 2 ]; then
        return 1
    fi
    if [ "$on_main_status" -ne 0 ]; then
        echo "[stage0-publish] skipping $EXPECTED_SHA because it is not on main ($latest_main)"
        return 3
    fi
    candidate_newer_than_latest && newer_status=0 || newer_status=$?
    if [ "$newer_status" -eq 2 ]; then
        return 1
    fi
    if [ "$newer_status" -ne 0 ]; then
        echo "[stage0-publish] skipping $EXPECTED_SHA because $FINAL_TAG already targets it or a newer commit"
        return 3
    fi

    candidate_record=$(create_candidate_release) || return 1
    validate_release_record \
        "$candidate_record" "" true "$CANDIDATE_TAG" "$EXPECTED_SHA" 0 || return 1
    IFS='|' read -r CANDIDATE_ID _draft _tag _target _published upload_url <<EOF
$candidate_record
EOF
    upload_base=${upload_url%%\{*}

    for asset_path do
        asset_name=$(basename "$asset_path")
        echo "[stage0-publish] uploading $asset_name to draft release $CANDIDATE_ID"
        upload_candidate_asset "$upload_base" "$asset_path" "$asset_name"
    done
    asset_records=$(candidate_asset_records) || return 1
    validate_candidate_assets "$asset_records" "$expected_names" || return 1

    # Resolve the predecessor before the final main guard. Pagination can take
    # long enough for main to advance; this lookup is read-only and must not
    # widen the guarded mutation window below.
    existing_ids=$(release_ids_for_tag) || return 1
    existing_id=$(select_single_optional_release "$existing_ids" "$FINAL_TAG") || return 1

    # Main or the alias can move during asset upload or release discovery.
    # This second guard is immediately before the short destructive cutover; a
    # superseded publisher only deletes its private draft and leaves the stable
    # release untouched.
    latest_main=$(current_main_sha) || return 1
    candidate_on_main "$latest_main" && on_main_status=0 || on_main_status=$?
    if [ "$on_main_status" -eq 2 ]; then
        cleanup_candidate
        return 1
    fi
    if [ "$on_main_status" -ne 0 ]; then
        echo "[stage0-publish] discarding candidate $CANDIDATE_ID; $EXPECTED_SHA is no longer on main ($latest_main)"
        cleanup_candidate
        return 3
    fi
    candidate_newer_than_latest "$existing_id" && newer_status=0 || newer_status=$?
    if [ "$newer_status" -eq 2 ]; then
        cleanup_candidate
        return 1
    fi
    if [ "$newer_status" -ne 0 ]; then
        echo "[stage0-publish] discarding candidate $CANDIDATE_ID; $FINAL_TAG already targets $EXPECTED_SHA or a newer commit"
        cleanup_candidate
        return 3
    fi

    # Move the existing ref before removing the old release; release deletion
    # leaves its tag intact. A failed move must retain the public predecessor.
    move_final_tag || return 1
    CUTOVER_STARTED=1
    if [ -n "$existing_id" ]; then
        echo "[stage0-publish] removing previous $FINAL_TAG release $existing_id"
        delete_release "$existing_id" || return 1
    fi
    promote_retry_file=$(mktemp "${TMPDIR:-/tmp}/stage0-promote-retry.XXXXXX") || return 1
    STAGE0_PROMOTE_RETRY_AFTER_FILE=$promote_retry_file
    promoted=false
    attempt=1
    promote_delay=$delay
    while [ "$attempt" -le "$attempts" ]; do
        : > "$promote_retry_file"
        promote_rc=0
        promoted_record=$(promote_candidate_release) || promote_rc=$?
        if [ "$promote_rc" -eq 0 ]; then
            if validate_release_record \
                    "$promoted_record" "$CANDIDATE_ID" false "$FINAL_TAG" \
                    "$EXPECTED_SHA" 1; then
                promoted=true
                break
            fi
            if [ "$attempt" -lt "$attempts" ]; then
                echo "[stage0-publish] promotion not authoritative yet (attempt $attempt/$attempts); retrying in ${delay}s" >&2
                if [ "$delay" -gt 0 ]; then
                    sleep "$delay"
                fi
            fi
        elif [ "$promote_rc" -eq "$STAGE0_API_RETRYABLE" ]; then
            if [ "$attempt" -lt "$attempts" ]; then
                promote_hint=$(cat "$promote_retry_file" 2>/dev/null || true)
                promote_wait=$promote_delay
                case "$promote_hint" in
                    '' | *[!0-9]*) ;;
                    *)
                        if [ "$promote_hint" -gt "$promote_wait" ]; then
                            promote_wait=$promote_hint
                        fi
                        ;;
                esac
                echo "[stage0-publish] promotion request failed transiently (attempt $attempt/$attempts); retrying in ${promote_wait}s" >&2
                if [ "$promote_wait" -gt 0 ]; then
                    sleep "$promote_wait"
                fi
                if [ "$promote_delay" -gt 0 ]; then
                    promote_delay=$((promote_delay * 2))
                    promote_cap=30
                    [ "$delay" -le "$promote_cap" ] || promote_cap=$delay
                    [ "$promote_delay" -le "$promote_cap" ] || promote_delay=$promote_cap
                fi
            fi
        else
            rm -f "$promote_retry_file"
            STAGE0_PROMOTE_RETRY_AFTER_FILE=
            return 1
        fi
        attempt=$((attempt + 1))
    done
    rm -f "$promote_retry_file"
    STAGE0_PROMOTE_RETRY_AFTER_FILE=
    if [ "$promoted" != true ]; then
        fail "candidate release $CANDIDATE_ID could not be promoted to $FINAL_TAG"
        return 1
    fi
    echo "[stage0-publish] promoted release $CANDIDATE_ID to $FINAL_TAG"
    CANDIDATE_ID=

    # Main advancing past the promoted commit is expected; main no longer
    # containing it (a rewrite during cutover) is not, and must stay red.
    latest_main=$(current_main_sha) || return 1
    candidate_on_main "$latest_main" && on_main_status=0 || on_main_status=$?
    if [ "$on_main_status" -ne 0 ]; then
        fail "main ${latest_main:-<unresolved>} no longer contains $EXPECTED_SHA after $FINAL_TAG cutover"
        return 1
    fi
}


[ "$#" -ge 6 ] || {
    usage >&2
    exit 2
}
REPO=$1
EXPECTED_SHA=$2
CANDIDATE_TAG=$3
NOTES_FILE=$4
shift 4

case "$REPO" in
    */*) ;;
    *)
        fail "repository must be OWNER/REPO: $REPO"
        exit 2
        ;;
esac
case "$EXPECTED_SHA" in
    *[!0-9a-f]* | "")
        fail "expected SHA must be lowercase hexadecimal"
        exit 2
        ;;
esac
[ "${#EXPECTED_SHA}" -eq 40 ] || {
    fail "expected SHA must contain 40 hexadecimal characters"
    exit 2
}
case "$CANDIDATE_TAG" in
    "" | *[!A-Za-z0-9._-]*)
        fail "candidate tag has invalid characters: $CANDIDATE_TAG"
        exit 2
        ;;
esac
[ "$CANDIDATE_TAG" != "$FINAL_TAG" ] || {
    fail "candidate tag must differ from $FINAL_TAG"
    exit 2
}
[ -s "$NOTES_FILE" ] || {
    fail "notes file is missing or empty: $NOTES_FILE"
    exit 2
}
for command in gh curl jq; do
    command -v "$command" >/dev/null 2>&1 || {
        fail "missing required command: $command"
        exit 2
    }
done

trap cleanup_candidate 0 1 2 15
publish_latest "$@"
trap - 0 1 2 15
