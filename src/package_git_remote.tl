(import stdlib.iterator)
(import stdlib.net.url)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)

(define package-dep-github-prefix : String
  "https://github.com/")

(defenum ResultGitRemote
  (:must-use)
  (Ok String)
  (Err String))

(define (github-part? [value : (& str)]) : bool
  (when
    (or (string.eq value "") (string.eq value ".") (string.eq value ".."))
    (return false))
  (for [i (iterator.range 0 (string.string-length value))]
    (let
      [c (string.string-ref value i)]
      (unless
        (or
          (and (>= c 'A') (<= c 'Z'))
          (and (>= c 'a') (<= c 'z'))
          (and (>= c '0') (<= c '9'))
          (= c '-')
          (= c '_')
          (= c '.'))
        (return false))))
  true)

;; Canonical GitHub shorthand spelling: `https://github.com/owner/repo.git`.
;; A configured `github-refs-origin` mirror rewrites only GitHub remotes.
(define (github-remote? [url : (& str)]) : bool
  (unless
    (string.is-string-prefix-at url (& package-dep-github-prefix) 0)
    (return false))
  (let
    [start (string.string-length (& package-dep-github-prefix))]
    [end (string.string-length url)]
    [slash (string.index-of-byte url start (cast '/' : u8))]
    (and
      (> slash start)
      (> end (+ slash 5))
      (string.is-string-prefix-at url ".git" (- end 4))
      (github-part? (string.substring-view url start (- slash start)))
      (github-part? (string.substring-view url (+ slash 1) (- end (+ slash 5)))))))

(define (git-remote-location? [path : (& str)]) : bool
  (or
    (string.is-string-prefix-at path "https://" 0)
    (string.is-string-prefix-at path "http://" 0)))

(define (git-remote-ascii-lower [c : char]) : char
  (if (and (>= c 'A') (<= c 'Z'))
    (cast (+ (cast c : i64) 32) : char)
    c))

(define (git-remote-segment-dotgit? [seg : (& str)]) : bool
  (and
    (= (string.string-length seg) 4)
    (= (string.string-ref seg 0) '.')
    (= (git-remote-ascii-lower (string.string-ref seg 1)) 'g')
    (= (git-remote-ascii-lower (string.string-ref seg 2)) 'i')
    (= (git-remote-ascii-lower (string.string-ref seg 3)) 't')))

;; Machine-local opt-in installed by `user_config_core` (`git-loopback-http`).
;; Off by default so production `(git ...)` remotes require `https://`.
(define git-remote-loopback-http-enabled : bool
  false)

(define (set-git-remote-loopback-http! [enabled : bool]) : unit
  (set! git-remote-loopback-http-enabled enabled))

(define (git-remote-loopback-http-enabled?) : bool
  git-remote-loopback-http-enabled)

(define (git-remote-loopback-host? [host : (& url.UrlHost)]) : bool
  (match host
    [(UrlHostIpv4 _) (string.eq (& (url.url-host-to-string host)) "127.0.0.1")]
    [(UrlHostIpv6 _) (string.eq (& (url.url-host-to-string host)) "[::1]")]
    [(UrlHostName _) false]))

;; Reject empty paths, empty segments (`//`), dot segments (`.` / `..`),
;; `.git` segments, and encoded path separators (`%2F` / `%5C`).
(define (git-remote-path-valid? [path : (& str)]) : bool
  (let
    [n : i64 (string.string-length path)]
    (when (or (<= n 1) (!= (string.string-ref path 0) '/')) (return false))
    (let
      [end : i64
        (if (= (string.string-ref path (- n 1)) '/')
          (- n 1)
          n)]
      (when (<= end 1) (return false))
      (let
        [start : i64 1]
        (while true
          (let
            [slash : i64 (string.index-of-byte path start (cast '/' : u8))]
            [seg-end : i64
              (if (or (< slash 0) (> slash end))
                end
                slash)]
            [seg (string.substring-view path start (- seg-end start))]
            (when
              (or
                (= (string.string-length seg) 0)
                (string.eq seg ".")
                (string.eq seg "..")
                (git-remote-segment-dotgit? seg)
                (string.contains seg "%2F")
                (string.contains seg "%5C"))
              (return false))
            (when (= seg-end end) (return true))
            (set! start (+ seg-end 1))
            (when (>= start end) (return false)))))
      false)))

;; Deterministically normalize a Git remote URL:
;; - `https://` only (`http://` allowed only for loopback IP literals 127.0.0.1
;;   or [::1] when ALLOW-LOOPBACK-HTTP is explicitly enabled)
;; - rejects credentials (`userinfo@`), query strings, fragments, control chars,
;;   NUL, backslashes, invalid ports
;; - lowercases scheme and host, strips default port (:443 for https, :80 for
;;   loopback http), preserves explicit non-default ports
;; - rejects empty path, `.`, `..`, empty segments, `.git` segments
;; - strips one trailing `/`, appends canonical `.git` suffix
(define (normalize-git-remote-with-loopback
  [raw : (& str)]
  [allow-loopback-http : bool]) : ResultGitRemote
  (match (url.parse-uri-reference raw (url.default-url-limits))
    [(UriReferenceErr error)
      (Err
        (match (& error.kind)
          [(UrlUserinfo) "remote URL must not contain credentials"]
          [(UrlBackslash) "remote URL must not contain backslashes"]
          [(or (UrlInvalidByte) (UrlEncodedControl))
            "remote URL contains invalid or control characters"]
          [(UrlInvalidPort) "remote URL has an invalid port"]
          [_ "has an invalid Git remote URL"]))]
    [(UriReferenceOk ref)
      (let
        [scheme : url.HttpScheme
          (match (& ref.scheme)
            [(UrlPartPresent name)
              (cond
                [(string.eq name "https") (url.HttpSchemeHttps)]
                [(string.eq name "http")
                  (if (and
                    allow-loopback-http
                    ref.authority
                    (git-remote-loopback-host? (& ref.host)))
                    (url.HttpSchemeHttp)
                    (return (Err "remote URL must use https://")))]
                [else (return (Err "remote URL must use https://"))])]
            [(UrlPartAbsent) (return (Err "remote URL must use https://"))])]
        (unless ref.authority (return (Err "remote URL must include a host")))
        (match (& ref.query)
          [(UrlPartPresent _)
            (return (Err "remote URL must not contain a query string"))]
          [(UrlPartAbsent) unit])
        (match (& ref.fragment)
          [(UrlPartPresent _)
            (return (Err "remote URL must not contain a fragment"))]
          [(UrlPartAbsent) unit])
        (unless
          (git-remote-path-valid? (& ref.path))
          (return
            (Err
              "remote URL path must be non-empty and must not contain `.`, `..`, empty segments, or `.git`")))
        (let
          [plen : i64 (string.string-length (& ref.path))]
          [pend : i64
            (if (= (string.string-ref (& ref.path) (- plen 1)) '/')
              (- plen 1)
              plen)]
          [base-path : String (string.substring (& ref.path) 0 pend)]
          [canonical-path : String
            (if (and
              (>= pend 4)
              (string.is-string-prefix-at (& base-path) ".git" (- pend 4)))
              base-path
              (str_cat.str-cat-scoped base-path ".git"))]
          [port : i64
            (if (< ref.port 0)
              (url.http-default-port (& scheme))
              ref.port)]
          [canonical : url.HttpUrl
            (url.HttpUrl
              scheme
              (url.url-host-copy (& ref.host))
              port
              canonical-path
              (url.UrlPartAbsent)
              (url.UrlPartAbsent))]
          (Ok (url.http-url-to-string (& canonical)))))]))

(define (normalize-git-remote [raw : (& str)]) : ResultGitRemote
  (normalize-git-remote-with-loopback raw git-remote-loopback-http-enabled))

;; Whether TEXT is already in canonical normalized Git remote URL form.
(define (git-remote-with-loopback?
  [text : (& str)]
  [allow-loopback-http : bool]) : bool
  (match (normalize-git-remote-with-loopback text allow-loopback-http)
    [(Ok normalized) (string.eq (& normalized) text)]
    [(Err _) false]))

(define (git-remote? [text : (& str)]) : bool
  (git-remote-with-loopback? text git-remote-loopback-http-enabled))

;; Normalize the URL prefix `location[0..hash)` of a normalized manifest
;; location. Legacy raw `"https://github.com/owner/repo?query#pin=..."` string
;; locations strip `?query` here while `(git ...)` rejects queries at parse time.
(define (git-remote-from-location [location : (& str)] [hash : i64]) : ResultGitRemote
  (let
    [raw (string.substring-view location 0 hash)]
    (if (string.is-string-prefix-at raw (& package-dep-github-prefix) 0)
      (let
        [q : i64 (string.index-of-byte raw 0 (cast '?' : u8))]
        (if (>= q 0)
          (normalize-git-remote (string.substring-view raw 0 q))
          (normalize-git-remote raw)))
      (normalize-git-remote raw))))

;; Validate optional `(subdir "P")`: a clean non-empty relative POSIX path
;; with no leading/trailing `/`, no `//`, no `.` or `..` segments, no `\`,
;; no `:`, no `.git` segment, and no NUL/control bytes.
(define (valid-subdir? [path : (& str)]) : bool
  (let
    [n : i64 (string.string-length path)]
    (when (= n 0) (return false))
    (when
      (or
        (= (string.string-ref path 0) '/')
        (= (string.string-ref path (- n 1)) '/'))
      (return false))
    (for [i (iterator.range 0 n)]
      (let
        [b : i64 (cast (string.string-ref path i) : i64)]
        (when (or (< b 32) (= b 127) (= b 92) (= b 58)) (return false))))
    (let
      [start : i64 0]
      (while true
        (let
          [slash : i64 (string.index-of-byte path start (cast '/' : u8))]
          [seg-end : i64
            (if (< slash 0)
              n
              slash)]
          [seg (string.substring-view path start (- seg-end start))]
          (when
            (or
              (= (string.string-length seg) 0)
              (string.eq seg ".")
              (string.eq seg "..")
              (git-remote-segment-dotgit? seg))
            (return false))
          (when (= seg-end n) (return true))
          (set! start (+ seg-end 1))
          (when (>= start n) (return false)))))
    false))

;; Relative path to `typelisp.pkg` inside a checkout for SUBDIR ("" for root).
(define (manifest-relative-path [subdir : (& str)]) : String
  (if (string.eq subdir "")
    "typelisp.pkg"
    (str_cat.str-cat-scoped (string.copy subdir) "/typelisp.pkg")))

;; Relative path to RELATIVE inside a checkout for SUBDIR ("" for root).
(define (entry-relative-path [subdir : (& str)] [relative : (& str)]) : String
  (if (string.eq subdir "")
    (string.copy relative)
    (str_cat.str-cat-scoped (string.copy subdir) "/" (string.copy relative))))