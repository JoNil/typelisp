#!/usr/bin/env sh

# Page and link contract of the generated docs site, checked in one awk pass.
#
# Source this file. doc_site_check_pages validates every page listed in
# PAGES_FILE (one path per line, in check order) against the site in SITE and
# repository paths at SOURCE_IDENTITY listed in SOURCE_PATHS. It
# prints the number of local links it checked. The first violation is printed
# as "FAIL: ..." on stderr and the function returns 1.
#
# Every page must carry the shared stylesheet, search and sidebar markers and
# mark its own sidebar entry as current. Every local href must name a file of
# the site, and an anchored href into an .html page must match an id="..."
# attribute there.
#
# Git Bash process launches are expensive on GitHub's Windows runner, so a
# probe per anchored link does not scale to the site's link count. This pass
# launches three processes for the whole site. Its checks are literal: every
# marker, page name and anchor string must occur exactly. An anchor matches
# wherever the target holds id="ANCHOR", so ids inside other attributes
# (data-id="...") still count.

doc_site_check_pages() {
    _dscp_site=$1
    _dscp_pages=$2
    _dscp_sources=$3
    _dscp_identity=$4
    _dscp_files=$(mktemp "${TMPDIR:-/tmp}/typelisp-doc-site-files.XXXXXX") ||
        return 1
    # Paths relative to the site, so a link resolves exactly when it names one
    # of its files. The site has no subdirectories or symlinks today, and a
    # "./" or ".." spelling fails rather than resolving through the filesystem.
    if ! (cd "$_dscp_site" && find . -type f) > "$_dscp_files"; then
        rm -f "$_dscp_files"
        echo "FAIL: cannot list docs-site files in $_dscp_site" >&2
        return 1
    fi
    _dscp_status=0
    LC_ALL=C awk -v site="$_dscp_site" -v pages_file="$_dscp_pages" \
        -v files_file="$_dscp_files" -v sources_file="$_dscp_sources" \
        -v source_identity="$_dscp_identity" '
    function fail(message) {
        if (page_source != "")
            message = message " [source " page_source "]"
        print "FAIL: " message > "/dev/stderr"
        failed = 1
        exit 1
    }
    function base(path, b) {
        b = path
        sub(/.*\//, "", b)
        return b
    }
    # Record every value that follows an id=" in the page, including ones that
    # overlap an earlier value, so lookup matches grep -q "id=\"ANCHOR\"".
    function index_ids(page, line, parts, n, k, q) {
        indexed[page] = 1
        while ((getline line < page) > 0) {
            n = split(line, parts, "id=\"")
            for (k = 2; k <= n; k++) {
                q = index(parts[k], "\"")
                if (q > 0)
                    ids[page SUBSEP substr(parts[k], 1, q - 1)] = 1
                else if (k < n)
                    ids[page SUBSEP parts[k] "id="] = 1
            }
        }
        close(page)
    }
    function require_marker(page, marker, message) {
        marker_count++
        marker_text[marker_count] = marker
        marker_message[marker_count] = base(page) " " message
    }
    BEGIN {
        repo = "https://github.com/JoNil/typelisp/"
        blob = repo "blob/" source_identity "/"
        tree = repo "tree/" source_identity "/"
        source_exists["."] = 1
        while ((getline line < sources_file) > 0) {
            source_exists[line] = 1
            while (sub(/\/[^/]+$/, "", line))
                source_exists[line] = 1
        }
        close(sources_file)
        while ((getline line < files_file) > 0) {
            sub(/^\.\//, "", line)
            exists[line] = 1
        }
        close(files_file)
        page_count = 0
        while ((getline line < pages_file) > 0) {
            if (line == "") continue
            page_count++
            pages[page_count] = line
        }
        close(pages_file)
        for (p = 1; p <= page_count; p++)
            index_ids(pages[p])

        link_count = 0
        for (p = 1; p <= page_count; p++) {
            page = pages[p]
            page_base = base(page)
            page_source = ""
            marker_count = 0
            require_marker(page, "href=\"typelisp-docs.css\"", "does not reference typelisp-docs.css")
            require_marker(page, "src=\"typelisp-docs-search-index.js\"", "does not reference the search index")
            require_marker(page, "src=\"typelisp-docs.js\"", "does not reference the search client")
            require_marker(page, "data-doc-search-input", "does not expose the search control")
            require_marker(page, "<nav class=\"tl-doc-stdlib-sidebar\" aria-label=\"Documentation tree\">", "does not include the documentation sidebar")
            require_marker(page, "href=\"stdlib.html\">stdlib</a>", "does not include the stdlib sidebar root")
            require_marker(page, "href=\"stdlib-io.html\"", "does not include representative stdlib module links")
            require_marker(page, "href=\"readme.html\"", "does not include the README language page link")
            require_marker(page, "href=\"spec.html\"", "does not include the SPEC language page link")
            if (page_base == "readme.html" || page_base == "spec.html")
                require_marker(page, "class=\"tl-doc-tree-link is-current\" aria-current=\"page\" href=\"" page_base "\"", "does not mark its language sidebar link as current")
            else if (page_base == "stdlib.html")
                require_marker(page, "class=\"tl-doc-tree-root is-current\" aria-current=\"page\" href=\"stdlib.html\"", "does not mark the stdlib root as current")
            else if (page_base ~ /^stdlib-.*\.html$/)
                require_marker(page, "class=\"tl-doc-tree-link is-current\" aria-current=\"page\" href=\"" page_base "\"", "does not mark its sidebar module link as current")
            for (m = 1; m <= marker_count; m++)
                found[m] = 0

            # Collect the hrefs in document order, as grep -o would report
            # them: a value ends at the first quote, which may belong to the
            # next href=" on the line, and then that one is not a new link.
            href_count = 0
            while ((getline line < page) > 0) {
                source_start = index(line, "data-doc-source=\"")
                if (source_start > 0) {
                    source_text = substr(line, source_start + 17)
                    source_end = index(source_text, "\"")
                    if (source_end > 0)
                        page_source = substr(source_text, 1, source_end - 1)
                }
                for (m = 1; m <= marker_count; m++)
                    if (!found[m] && index(line, marker_text[m]) > 0)
                        found[m] = 1
                n = split(line, parts, "href=\"")
                for (k = 2; k <= n; k++) {
                    q = index(parts[k], "\"")
                    if (q > 0) {
                        value = substr(parts[k], 1, q - 1)
                    } else if (k < n) {
                        value = parts[k] "href="
                        k++
                    } else {
                        continue
                    }
                    # Each whitespace-separated word of a value is a link.
                    words = split(value, word, /[ \t]+/)
                    for (w = 1; w <= words; w++)
                        if (word[w] != "")
                            hrefs[++href_count] = word[w]
                }
            }
            close(page)
            for (m = 1; m <= marker_count; m++)
                if (!found[m])
                    fail(marker_message[m])

            for (h = 1; h <= href_count; h++) {
                href = hrefs[h]
                source_path = ""
                if (index(href, blob) == 1)
                    source_path = substr(href, length(blob) + 1)
                else if (index(href, tree) == 1)
                    source_path = substr(href, length(tree) + 1)
                if (source_path != "") {
                    sub(/[?#].*/, "", source_path)
                    if (source_path != "" && !(source_path in source_exists))
                        fail(page_base ": dead repository source link '\''" href "'\'' (missing " source_path ")")
                }
                if (index(href, "://") > 0 || href ~ /^\/\// || href ~ /^mailto:/)
                    continue
                link_count++
                hash = index(href, "#")
                if (hash > 0) {
                    path = substr(href, 1, hash - 1)
                    anchor = substr(href, hash + 1)
                } else {
                    path = href
                    anchor = ""
                }
                if (path != "") {
                    if (!(path in exists))
                        fail(page_base ": dead local link '\''" href "'\'' (missing " path ")")
                    target = site "/" path
                } else {
                    target = page
                }
                if (anchor != "" && target ~ /\.html$/) {
                    if (!(target in indexed))
                        index_ids(target)
                    if (!((target SUBSEP anchor) in ids))
                        fail(page_base ": link '\''" href "'\'' has no matching id=\"" anchor "\" in " base(target))
                }
            }
        }
        print link_count
    }
    ' || _dscp_status=$?
    rm -f "$_dscp_files"
    return "$_dscp_status"
}

# Fixture self-test: the checks above must accept a conforming site and name
# each kind of violation. Runs in a few processes per case.
