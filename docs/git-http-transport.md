# Git smart-HTTP transport

`src/git_http_transport_core.tl` runs one `git_protocol_core` fetch session
over the smart HTTP protocol, composed on the injected-I/O exchange in
`stdlib/net/http_exchange.tl`. It opens no socket and never performs I/O
itself. The caller connects, waits and enforces deadlines.
[Package pins](packages.md) use this transport through
`src/package_git_refs.tl`: inactive pins for ref discovery, and active pins
for the `git_acquire_core` fetch and checkout (#7081).

## Requests

`git-http-endpoint` takes a parsed `url.HttpUrl` for the repository and
derives two URLs. It drops exactly one trailing `/` from the path and appends
`/info/refs` for discovery and `/git-upload-pack` for the POST. Any existing
query is kept on both requests. `service=git-upload-pack` is appended to the
discovery query only, joined with `&`. A repository URL with a fragment, or
with a query that already names `service`, is refused. Userinfo never gets
this far, because `url.parse-http-url` rejects it.

A fetch is two exchanges, or three for an ls-refs session over v2:

1. `GET <repo>/info/refs?service=git-upload-pack` with `Git-Protocol:
   version=2`. The response must be `200` with media type
   `application/x-git-upload-pack-advertisement`. The media type is compared
   after lowercasing and stripping parameters and whitespace, and there must
   be exactly one `Content-Type`. The body must start with the
   `# service=git-upload-pack` packet and its flush, or with `version 2`;
   only a v2 server may omit the service header. The advertisement must end
   at the flush that completes it.
2. For a session from `git-session-new-ls-refs` over v2, a `POST
   <repo>/git-upload-pack` carrying the session's ls-refs request (its ref
   prefixes, `peel`, `symrefs`, and `unborn` when advertised). It is checked
   like the fetch POST below, and its response must end at the list's flush.
   Over v0/v1 no request is sent: the advertised refs under the prefixes are
   listed instead.
3. `POST <repo>/git-upload-pack` with `Content-Type:
   application/x-git-upload-pack-request`, `Accept:
   application/x-git-upload-pack-result` and a fixed-length body holding the
   session's request. `Git-Protocol: version=2` is sent only when the server
   advertised v2. A v0/v1 fallback POST omits it, so the server cannot answer
   in a protocol the request was not written for. The response must be `200`
   with media type `application/x-git-upload-pack-result`.

A request is sent only after the previous response body has ended. If that
response left its connection open, the next request reuses it.

Each response body is fed to the session as it arrives. Pack bytes leave as
`GitHttpPack` events, one per sideband packet, so the pack is never buffered
whole. Bytes after the session's terminal flush are a protocol error.
Response-body wire bytes, including chunk framing and trailers, are charged to
one cumulative budget for the whole session as the exchange consumes them.

## Driving

Start with `git-http-start endpoint session limits connection`, then call
`git-http-step` on each `GitHttpWait`. `HttpExchangeAdvance` means step again
immediately; any other interest means wait for that transport readiness, as
for an exchange step. Each step makes at most one exchange call. If the
response closes the connection the next request needs, the adapter returns
`GitHttpNeedConnection`; supply a fresh connection to the same origin with
`git-http-connect`. An ls-refs session reports the listed refs once as
`GitHttpRefs` after both the Git flush and HTTP body completion. Until
then, trailing payload, bad chunk framing, truncation or cancellation
discards the pending listing. A caller that only needs the listing can
drop the transport here. A fetch continues with `GitHttpNeedWants` until
the caller passes the wants to `git-http-want`. `GitHttpComplete` returns the
session facts and the POST's connection disposition.

Passing `HttpExchangeCancel` or `HttpExchangeTimeout` closes the current
connection at once and fails with `GitHttpCancelled` or `GitHttpTimedOut`.
Dropping a transport also closes its connection.

On each wait the acquisition driver reports `git-http-wire-bytes`, the
monotonic sum of accepted request bytes and consumed response bytes for
completed exchanges and the current HTTP exchange. A completed exchange's
final counters are included before the next request starts or a fresh
connection is requested. Only increases indicate transfer progress. An
`HttpExchangeAdvance` can also mean that the session has buffered work to do.
This progress counter is not the response-body budget: it includes request
heads, request bodies and response heads. The cumulative body budget charges
only `response-body-consumed`, retains its remaining balance across ls-refs,
fetch and fresh connections, and is never reset per response.

## Version 1 policy

- No retries. A redirect (3xx) fails as `GitHttpRedirect`, and `401` or `407`
  fails as `GitHttpAuthentication`. Nothing is followed or replayed, so no
  credential, cookie or request body crosses to another origin or downgrades
  to plain HTTP. Redirect and authentication policy can be layered on later
  through `http_redirect_chain`.
- Ref listing is optional. A session from `git-session-new` fetches the
  object IDs it was given and sends no ls-refs request. An ls-refs session's
  list is bounded by the session's `max-refs` and by
  `GitLsRefsOptions.max-bytes` of response payload. Both bounds are checked
  per packet, before the flush.
- Bounds (`GitHttpLimits`, integer byte counts, all positive):
  - The exchange limits bound heads, chunks and each I/O call. The adapter
    allocates one `io-bytes` decode buffer per session (16 KiB default), the
    exchange allocates one receive buffer of that size per open request, and a
    POST holds one request string and upload framing buffer bounded by
    `max-request-bytes` and the upload limits. Declared lengths and the
    cumulative budget do not reserve memory; response bodies stream through
    the session, and the coordinator's pack/object limits bound retained pack
    and object storage.
  - `max-request-bytes` (default 1 MiB) bounds each POST body. A want list
    longer than the session's `max-refs` also fails, before any POST byte is
    written.
  - `max-discovery-bytes` (default 32 MiB) and `max-response-bytes` (default
    4 GiB) bound each discovery and upload-pack response payload separately,
    whether its length is declared or counted.
  - `max-body-wire-bytes` (default 4 GiB) bounds the cumulative response-body
    wire bytes of the whole session, including chunk framing and trailers. It
    excludes request heads, request bodies and response heads. A declared
    length above the remaining balance is rejected before consuming body
    bytes; otherwise pending, data and complete steps check the exchange
    snapshot and terminal counts before any protocol feed or success, and a
    body failure whose consumed wire bytes exceed the remaining balance reports
    this budget before its exchange fault. An in-budget body failure still
    keeps its exchange error mapping. The balance is subtracted once on
    completion.
    Exceeding either a payload cap or this budget fails as `GitHttpBodyLimit`
    for that request and abandons or closes its connection once, including a
    reusable disposition, without closing a connection the exchange already
    closed.
  - The session's own limits bound refs, capabilities and remote text.
- Package checkouts (`git_acquire_http_core.fetch`) keep the stricter link and
  `acquire.Request.limits` bounds: each POST is bounded by the smaller
  `max-request-bytes` (4 KiB default from `acquire.default-limits` versus the
  1 MiB link default), and cumulative response-body wire bytes by the smaller
  of the link `max-body-wire-bytes` and the coordinator `max-wire-bytes`
  (96 MiB default versus the 4 GiB link default). The link's per-discovery
  and per-response payload caps remain unchanged. The same request's
  pack/object limits still bound 64 MiB pack bytes, 128 MiB inflated bytes and
  128 MiB pack object bytes, and the 16 MiB default object ceiling applies to
  commit/tag verification lookup (`resolve-commit`), not to every blob.
  Redirect refusal still applies, as described in [packages](packages.md).
- A package checkout times out after 600 seconds of inactivity. Only these
  renew the deadline:
  - each successful connection, including a fresh one for a later request;
  - a readiness wait that reports a higher cumulative wire-byte total
    (`git-http-wire-bytes`, above) than any earlier wait;
  - each completed acquisition phase of the exchange: refs resolved,
    negotiation agreed, pack received and pack verified;
  - progress through the tree while planning and staging: an object found,
    a blob verified, a directory created or a file finished.

  Polling alone does not renew it: a wait that brings no new bytes, including
  after `HttpExchangeAdvance`, and a cancellation check leave the deadline
  unchanged. Sideband progress text past the session's `max-progress-bytes`
  is suppressed, but its bytes are not exempt from the cumulative
  response-body budget. They also raise the wire total, so that budget is
  what stops a server that keeps sending them.
- Inactive ref listing keeps its standalone limits: it bounds the discovery
  and ls-refs payloads by the link's `max-discovery-bytes`/
  `max-response-bytes` (32 MiB each in its configuration) and uses the default
  4 GiB cumulative body budget; it sends no fetch POST.
- Errors (`GitHttpError`) say which request failed and why. They carry
  status codes and categories but never a URL, header or response byte.
  The exception is `GitHttpRemoteFailed`: remote `ERR` text that the session
  has sanitized and cut to `max-text-bytes`.
- `GitHttpBodyLimit` maps to the coordinator's typed `WireLimit`, which stops
  before any stage checkout result or cache publication.

## Fixtures

`src/git_http_transport_tests.tl` replays real `git http-backend` bodies (git
2.56) for a one-commit repository through scripted HTTP/1.1 connections:
discovery, ls-refs and fetch results. It covers every read split from 1 to 17
bytes, ls-refs followed by choosing a want and fetching it, fixed and chunked
framing, and failures in status, media type, preamble, size, truncation and
cancellation. `tests/integration/git_http_transport_smoke.tl` runs the same
harness natively.

To regenerate the fixtures, run this in a scratch directory:

```sh
export GIT_AUTHOR_NAME=t GIT_AUTHOR_EMAIL=t@e GIT_COMMITTER_NAME=t \
  GIT_COMMITTER_EMAIL=t@e GIT_AUTHOR_DATE=2000-01-01T00:00:00Z \
  GIT_COMMITTER_DATE=2000-01-01T00:00:00Z
git init -q -b main work && printf 'hi\n' > work/a
git -C work add a && git -C work -c commit.gpgsign=false commit -qm one
git clone -q --bare work repo.git   # HEAD f8b5a0a4a14b1c03b92881af972930cd93adf4a6
cgi() { env -i PATH="$PATH" GIT_PROJECT_ROOT="$PWD" GIT_HTTP_EXPORT_ALL=1 \
  REQUEST_METHOD="$1" PATH_INFO="$2" QUERY_STRING="$3" CONTENT_TYPE="$4" \
  GIT_PROTOCOL="$5" CONTENT_LENGTH="$6" git http-backend; }
cgi GET /repo.git/info/refs service=git-upload-pack "" version=2 > v2-refs.cgi
cgi GET /repo.git/info/refs service=git-upload-pack "" "" > v0-refs.cgi
```

Write the session's requests to `ls-req`, `v2-req` and `v0-req`. These are
`gh-ls-request` (prefixes `HEAD` and `refs/heads/`), `gh-v2-request` and
`gh-v0-request` in the tests. The fetch requests are a shallow, `ofs-delta`
fetch of the commit above. Then run:

```sh
cgi POST /repo.git/git-upload-pack "" application/x-git-upload-pack-request \
  version=2 "$(wc -c < ls-req)" < ls-req > ls-refs.cgi
cgi POST /repo.git/git-upload-pack "" application/x-git-upload-pack-request \
  version=2 "$(wc -c < v2-req)" < v2-req > v2-fetch.cgi
cgi POST /repo.git/git-upload-pack "" application/x-git-upload-pack-request \
  "" "$(wc -c < v0-req)" < v0-req > v0-fetch.cgi
```

Keep only the body after the CGI headers' blank line, hex-encode it into
`gh-v2-refs`, `gh-v0-refs`, `gh-ls-refs`, `gh-v2-fetch` and `gh-v0-fetch`,
and set `gh-pack` to the concatenated sideband-1 payload. Progress text
differs between git versions, so `gh-pack` must be refreshed at the same time.
