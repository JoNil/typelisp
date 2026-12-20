;; Native GitHub smart HTTP(S) for package pins: the ref of an inactive pin,
;; and the verified checkout of an active one. Every connection of one
;; operation shares a deadline, DNS snapshot and verified TLS session. The
;; caller owns a scratch arena for the entire operation. Only hex IDs, the
;; verified commit object, the encoded inventory, a bounded report and a
;; closed error escape it.
(import git_acquire_core as acquire)
(import git_acquire_http_core as acquire_http)
(import git_checkout_inventory_core as inv)
(import git_checkout_materialize_core as materialize)
(import git_checkout_plan_core as plan)
(import git_http_transport_core as gh)
(import git_object_core as git)
(import git_protocol_core as proto)
(import package_dep_core as dep)
(import stdlib.byte_buf)
(cfg test (import stdlib.test))
(import stdlib.clone)
(import stdlib.fs_rooted as rooted)
(import stdlib.net)
(import stdlib.net.http_connector as connector)
(import stdlib.net.http_exchange as exchange)
(import stdlib.net.resolver)
(import stdlib.net.resolver_config)
(cfg (not windows) (import stdlib.net.resolver_config_linux as system_dns))
(cfg windows (import stdlib.net.resolver_config_windows as system_dns))
(import stdlib.net.resolver_socket)
(cfg (not windows) (import stdlib.net_linux as sockets))
(cfg windows (import stdlib.net_windows as sockets))
(import stdlib.net.url)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)

(defenum ResultCommit
  (:must-use)
  (Ok String)
  (Err String))

(clone.gen-clone ResultCommit)

;; Lazily take one snapshot for the lock pass. The Windows adapter query
;; uses a dynamically loaded system function outside temporary arenas.
(defenum SystemDns
  (Unloaded)
  (Loaded resolver_config.ResolverConfigResult))

(define (load-dns! [dns : (&mut SystemDns)]) : unit
  (match (& (deref dns))
    [(Unloaded) (set! (deref dns) (Loaded (system_dns.load-system)))]
    [(Loaded _) unit]))

;; The closed reason a connection attempt failed.
(defenum ConnectFailure
  (NotFailed)
  (Unresolved)
  (Untrusted)
  (Handshake)
  (ConnectTimedOut)
  (Unreachable))

(define (connect-message [failure : (& ConnectFailure)]) : String
  (match failure
    [(Unresolved) "could not resolve the remote host"]
    [(Untrusted) "failed TLS certificate verification"]
    [(Handshake) "failed the TLS handshake"]
    [(ConnectTimedOut) "timed out connecting to the remote"]
    [_ "could not connect to the remote"]))

(defenum Connection
  (:cleanup drop-connection)
  (:must-use)
  (Open exchange.HttpExchangeConnection (:owned))
  (Failed ConnectFailure))

(define (connect
  [dns : (&mut resolver.Resolver)]
  [tls : (&mut connector.HttpTlsSession)]
  [origin : (& url.HttpOrigin)]
  [deadline : i64]
  [cancelled? : (-> bool)]) : Connection
  (let
    [config (connector.default-connector-config)]
    [adapter (sockets.adapter)]
    (set! config.deadlines.overall (connector.HttpOverallAbsoluteMs deadline))
    (match (connector.connect-origin-tls!
      dns
      origin
      config
      tls
      (resolver_socket.capabilities (& adapter) cancelled?))
      [(HttpConnectOk stream)
        (let
          [connected : connector.HttpConnectedStream stream]
          (connector.connected-stream-set-limits!
            (&mut connected)
            (net.NetLimits (net.Deadline deadline) cancelled? 1024))
          (Open (connector.connected-stream-into-connection connected)))]
      [(HttpConnectErr error)
        (Failed
          (match (& error.kind)
            [(or (DnsInvalidName) (DnsNotFound) (DnsNoData) (DnsFailed))
              (Unresolved)]
            [(or (TlsTrustUnavailable) (TlsUntrusted) (TlsIdentityMismatch)
                 (TlsCertificateInvalid))
              (Untrusted)]
            [(TlsHandshakeFailed) (Handshake)]
            [(TimedOut) (ConnectTimedOut)]
            [_ (Unreachable)]))])))

(define (failure [error : gh.GitHttpError]) : String
  (match error
    [(GitHttpRedirect _ _) "refused a redirect"]
    [(GitHttpAuthentication _ _) "requires authentication"]
    [(GitHttpStatus _ _) "returned an HTTP error"]
    [(GitHttpTimedOut _) "timed out listing refs"]
    [(GitHttpCancelled _) "ref listing cancelled"]
    [(or (GitHttpBodyLimit _) (GitHttpProtocol _ (RefLimit)))
      "exceeded the ref listing limit"]
    [(GitHttpRemoteFailed _) "refused to list refs"]
    [_ "returned an invalid ref listing"]))

(defenum Dns
  (Ready resolver.Resolver)
  (Unavailable))

;; A named host resolves through the lock pass's system snapshot. An IP
;; literal, such as a loopback mirror, never consults the system resolver.
(define (open-dns [snapshot : (& SystemDns)] [repository : (& url.HttpUrl)]) : Dns
  (let
    [config
      (match (& repository.host)
        [(UrlHostName _)
          (match snapshot
            [(Loaded data) (resolver_config.clone-resolver-config-result data)]
            [(Unloaded) (return (Unavailable))])]
        [_
          (match (resolver_config.parse-hosts (byte_buf.str-as-bytes ""))
            [(HostsSnapshotOk hosts)
              (resolver_config.ResolverConfigOk
                (resolver_config.from-hosts hosts))]
            [(HostsSnapshotErr error) (resolver_config.ResolverConfigErr error)])])]
    (match (resolver.open config 0)
      [(OpenFailed _) (Unavailable)]
      [(Opened state) (Ready state)])))

(define (verified-tls) : connector.HttpTlsSession
  (connector.tls-session
    (connector.HttpTlsVerified (connector.tls-profile-system))))

(define (listing
  [snapshot : (& SystemDns)]
  [repository : (& url.HttpUrl)]
  [name : (& str)]
  [deadline : i64]
  [cancelled? : (-> bool)]) : ResultCommit
  (let
    [endpoint
      (match (gh.git-http-endpoint repository)
        [(Ok endpoint) endpoint]
        [(Err) (return (Err "has an invalid Git endpoint"))])]
    [origin (url.http-url-origin repository)]
    [dns
      (match (open-dns snapshot repository)
        [(Unavailable) (return (Err "could not load the system resolver"))]
        [(Ready state) state])]
    [tls (verified-tls)]
    [limits (gh.git-http-default-limits)]
    [prefixes : (__tl_dyn-array String) (__tl_make-array String 1)]
    (set! (array-ref prefixes 0) (string.copy name))
    (set! limits.max-response-bytes limits.max-discovery-bytes)
    (let
      [session
        (proto.git-session-new-ls-refs
          (proto.GitLsRefsOptions prefixes true limits.max-response-bytes)
          (proto.GitFetchOptions true false false)
          (proto.git-protocol-default-limits))]
      [step : gh.GitHttpStep
        (match (connect (&mut dns) (&mut tls) (& origin) deadline cancelled?)
          [(Failed reason) (return (Err (connect-message (& reason))))]
          [(Open connection)
            (gh.git-http-start endpoint session limits connection)])]
      (while true
        (match step
          [(GitHttpWait _ transport)
            (set!
              step
              (gh.git-http-step
                transport
                (cond
                  [(cancelled?) (exchange.HttpExchangeCancel)]
                  [(>= (sockets.now-ms 0) deadline)
                    (exchange.HttpExchangeTimeout)]
                  [else (exchange.HttpExchangeContinue)])))]
          [(GitHttpNeedConnection transport)
            (match (connect
              (&mut dns)
              (&mut tls)
              (& origin)
              deadline
              cancelled?)
              [(Failed reason)
                (gh.git-http-abandon transport)
                (return (Err (connect-message (& reason))))]
              [(Open connection)
                (set! step (gh.git-http-connect transport connection))])]
          [(GitHttpRefs refs transport)
            ;; The transport releases the listing only after the response
            ;; body ends cleanly. Never supply wants or request a pack.
            (let
              [session (gh.git-http-session (& transport))]
              [selected (proto.git-named-ref (& session.advert) (& refs) name)]
              (gh.git-http-abandon transport)
              (when (cancelled?) (return (Err "ref listing cancelled")))
              (when
                (>= (sockets.now-ms 0) deadline)
                (return (Err "timed out listing refs")))
              (return
                (match selected
                  [(Found id (Absent)) (Ok id.hex)]
                  [(Found _ (Present peeled)) (Ok peeled.hex)]
                  [(Symbolic) (Err "advertised a symbolic ref")]
                  [_ (Err "did not advertise the requested ref")])))]
          [(GitHttpFailed error) (return (Err (failure error)))]
          [(GitHttpNeedWants transport)
            (gh.git-http-abandon transport)
            (return (Err "returned an unexpected fetch response"))]
          [(GitHttpPack _ transport)
            (gh.git-http-abandon transport)
            (return (Err "returned an unexpected fetch response"))]
          [(GitHttpProgress _ transport)
            (gh.git-http-abandon transport)
            (return (Err "returned an unexpected fetch response"))]
          [(GitHttpShallow _ transport)
            (gh.git-http-abandon transport)
            (return (Err "returned an unexpected fetch response"))]
          [(GitHttpComplete _ disposition)
            (exchange.exchange-drop-disposition disposition)
            (return (Err "returned an unexpected fetch response"))]))
      (gh.git-http-drop-step step)
      (Err "ref listing cancelled"))))

;; The repository a GitHub REMOTE names, or its path under MIRROR. The
;; manifest loader admits only `https://github.com/` remotes here.
(define (repository-target [remote : (& str)] [mirror : (& str)]) : String
  (let
    [start (- (string.string-length (& dep.package-dep-github-prefix)) 1)]
    (cond
      [(not
          (string.is-string-prefix-at
            remote
            (& dep.package-dep-github-prefix)
            0))
        ""]
      [(string.eq mirror "") (string.copy remote)]
      [else
        (str_cat.str-cat
          (string.copy mirror)
          (string.substring
            remote
            start
            (- (string.string-length remote) start)))])))

(define (ref-name [tag? : bool] [value : (& str)]) : String
  (string.concat3-borrowed
    (if tag?
      "refs/tags/"
      "refs/heads/")
    value
    ""))

(define (valid-ref? [name : (& str)]) : bool
  (and
    (git.git-object-refname-valid? name false)
    (proto.git-protocol-ref-prefix-valid? name)))

(define (resolve
  [snapshot : (& SystemDns)]
  [remote : (& str)]
  [mirror : (& str)]
  [tag? : bool]
  [value : (& str)]
  [cancelled? : (-> bool)]) : ResultCommit
  (let
    [name (ref-name tag? value)]
    [target (repository-target remote mirror)]
    (unless
      (and (not (string.eq (& target) "")) (valid-ref? (& name)))
      (return (Err "has an invalid GitHub ref")))
    (match (url.parse-http-url (& target) (url.default-url-limits))
      [(HttpUrlErr _) (Err "has an invalid GitHub URL")]
      [(HttpUrlOk repository)
        (listing
          snapshot
          (& repository)
          (& name)
          (connector.saturating-add-ms (sockets.now-ms 0) 60000)
          cancelled?)])))

;; --- active checkouts ---------------------------------------------------------
(define checkout-timeout-ms : i64
  600000)

;; No path, transport data or allocation from checkout scratch survives a
;; failure. Human diagnostics and machine reasons use this same classification.
(defenum Reason
  (InvalidGithubPin)
  (InvalidPin)
  (InvalidUrl)
  (Resolver)
  (Connect ConnectFailure)
  (Transport acquire.Fault)
  (Unadvertised)
  (Remote)
  (MissingRef)
  (Cancelled)
  (Limit)
  (Protocol)
  (Pack)
  (Verification)
  (Tree)
  (Write)
  (Inventory))

;; The verified commit ID, its raw object and the encoded inventory.
(defenum ResultCheckout
  (:must-use)
  (Ok String String String)
  (Err Reason))

(clone.gen-clone ResultCheckout)

(define (fault-message [fault : (& acquire.Fault)]) : String
  (match fault
    [(Redirect) "refused a redirect"]
    [(Authentication) "requires authentication"]
    [(HttpStatus) "returned an HTTP error"]
    [(TimedOut) "timed out fetching the checkout"]
    [(Refused) "has an invalid Git endpoint"]
    [_ "could not fetch from the remote"]))

(define (checkout-message [error : Reason]) : String
  (match error
    [(InvalidUrl) "has an invalid GitHub URL"]
    [(Resolver) "could not load the system resolver"]
    [(Connect reason) (connect-message (& reason))]
    [(Unadvertised) "did not serve the requested revision"]
    [(Remote) "refused to serve the requested revision"]
    [(MissingRef) "did not advertise the requested ref"]
    [(InvalidGithubPin) "has an invalid GitHub pin"]
    [(InvalidPin) "has an invalid pin"]
    [(Transport fault) (fault-message (& fault))]
    [(Cancelled) "checkout cancelled"]
    [(Limit) "exceeded the fetch limits"]
    [(Tree) "has an unsupported or invalid tree"]
    [(Write) "could not write the checkout"]
    [(Inventory) "returned an invalid tree"]
    [(or (Protocol) (Pack) (Verification)) "returned an invalid pack"]))

;; The deadline stops the exchange and the writer through their cancel
;; polls, so a stop without a requested cancel past the deadline timed out.
(define (checkout-reason
  [error : (& acquire.Error)]
  [failed : ConnectFailure]
  [requested : bool]
  [expired : bool]) : Reason
  (when requested (return (Cancelled)))
  (match error
    [(or (Cancelled) (Materialize (Cancelled _)) (Pack (Cancelled)))
      (if expired
        (Transport (TimedOut))
        (Cancelled))]
    [(Transport fault)
      (match failed
        [(NotFailed) (Transport fault)]
        [_ (Connect failed)])]
    [(Unadvertised) (Unadvertised)]
    [(Remote) (Remote)]
    [(or (Unborn) (SymbolicRef)) (MissingRef)]
    [(InvalidPin) (InvalidPin)]
    [(or (InvalidLimits) (WireLimit) (RequestLimit) (Protocol (RefLimit)))
      (Limit)]
    [(or (Plan _) (Materialize (Blob _ _))) (Tree)]
    [(Materialize _) (Write)]
    [(Inventory) (Inventory)]
    [(or (Protocol _) (Capability _)) (Protocol)]
    [(Pack _) (Pack)]
    [(or (InvalidPeel) (WrongKind) (ObjectVerification)) (Verification)]))

;; The link's callbacks run synchronously inside `acquire_http.fetch`, before
;; the borrows of this frame end. Only their opaque addresses cross the plain
;; callback ABI, the same way the coordinator passes its pack store.
(define (fetch-through
  [dns : (&mut pool resolver.Resolver)]
  [tls : (&mut pool connector.HttpTlsSession)]
  [failed : (&mut pool ConnectFailure)]
  [origin : (& pool url.HttpOrigin)]
  [repository : url.HttpUrl]
  [request : acquire.Request]
  [deadline : i64]
  [cancelled? : (-> bool)]
  [report : (&mut acquire.Report)]
  [observe : (-> acquire.Event unit)]) : acquire.ResultVerified
  (let
    [origin-at : (Ptr url.HttpOrigin)
      (unsafe
        (ptr-read (ptr-cast (ptr-addr-of origin) : (Ptr (Ptr url.HttpOrigin)))))]
    [dns-at : (Ptr resolver.Resolver)
      (unsafe
        (ptr-read (ptr-cast (ptr-addr-of dns) : (Ptr (Ptr resolver.Resolver)))))]
    [tls-at : (Ptr connector.HttpTlsSession)
      (unsafe
        (ptr-read
          (ptr-cast (ptr-addr-of tls) : (Ptr (Ptr connector.HttpTlsSession)))))]
    [failed-at : (Ptr ConnectFailure)
      (unsafe
        (ptr-read (ptr-cast (ptr-addr-of failed) : (Ptr (Ptr ConnectFailure)))))]
    [link
      (acquire_http.Link
        repository
        (gh.git-http-default-limits)
        (lambda () : acquire_http.Connection
          (match (unsafe
            (connect
              (ptr-read
                (ptr-cast
                  (ptr-addr-of dns-at)
                  : (Ptr (&mut pool resolver.Resolver))))
              (ptr-read
                (ptr-cast
                  (ptr-addr-of tls-at)
                  : (Ptr (&mut pool connector.HttpTlsSession))))
              (ptr-read
                (ptr-cast
                  (ptr-addr-of origin-at)
                  : (Ptr (& pool url.HttpOrigin))))
              deadline
              cancelled?))
            [(Open connection) (acquire_http.Open connection)]
            [(Failed reason)
              (unsafe
                (set!
                  (deref
                    (ptr-read
                      (ptr-cast
                        (ptr-addr-of failed-at)
                        : (Ptr (&mut pool ConnectFailure)))))
                  reason))
              (acquire_http.Unavailable)]))
        (lambda ([_interest : exchange.HttpExchangeInterest]) : exchange.HttpExchangeControl
          (cond
            [(cancelled?) (exchange.HttpExchangeCancel)]
            [(>= (sockets.now-ms 0) deadline) (exchange.HttpExchangeTimeout)]
            [else (exchange.HttpExchangeContinue)]))
        (lambda () : bool
          (and (not (cancelled?)) (< (sockets.now-ms 0) deadline))))]
    (acquire_http.fetch link request report observe)))

;; One active package pin, fetched fresh and verified natively: its commit's
;; tree is written through STAGE, which the caller's cache transaction owns,
;; admits and publishes. CANCELLED? stops the exchange and POLL the checkout,
;; which polls inside arenas of its own under the writer's own callback type. Exact IDs are requested as such: the server alone
;; decides whether it serves one, with no retry, weaker request or fallback.
(define (checkout!
  [snapshot : (& SystemDns)]
  [remote : (& str)]
  [mirror : (& str)]
  [kind : acquire.RefKind]
  [value : (& str)]
  [stage : (& rooted.Directory)]
  [cancelled? : (-> bool)]
  [poll : (-> materialize.Poll bool)]
  [report : (&mut acquire.Report)]
  [observe : (-> acquire.Event unit)]) : ResultCheckout
  (let
    [target (repository-target remote mirror)]
    [pin : git.GitRevSelector
      (match kind
        [(ExactId) (git.GitRevSelector.ExactId (string.copy value))]
        [(Tag) (git.GitRevSelector.Tag (ref-name true value))]
        [(Branch) (git.GitRevSelector.Branch (ref-name false value))])]
    [_
      (unless
        (and
          (not (string.eq (& target) ""))
          (match (& pin)
            [(ExactId _) true]
            [(or (Branch name) (Tag name)) (valid-ref? name)]))
        (return (Err (InvalidGithubPin))))]
    [repository
      (match (url.parse-http-url (& target) (url.default-url-limits))
        [(HttpUrlErr _) (return (Err (InvalidUrl)))]
        [(HttpUrlOk repository) repository])]
    [dns
      (match (open-dns snapshot (& repository))
        [(Unavailable) (return (Err (Resolver)))]
        [(Ready state) state])]
    [tls (verified-tls)]
    [failed : ConnectFailure (NotFailed)]
    [origin (url.http-url-origin (& repository))]
    [deadline
      (connector.saturating-add-ms (sockets.now-ms 0) checkout-timeout-ms)]
    [fetched
      (fetch-through
        (&mut dns)
        (&mut tls)
        (&mut failed)
        (& origin)
        repository
        (acquire.Request pin (acquire.Any) (acquire.default-limits))
        deadline
        cancelled?
        report
        observe)]
    (match (acquire.fetch-checkout!
      fetched
      (deref report)
      (plan.v1-limits)
      (materialize.Options false)
      stage
      (lambda ([at : materialize.Poll]) : bool
        (or (poll at) (>= (sockets.now-ms 0) deadline)))
      observe)
      [(Err failure)
        (set! (deref report) failure.report)
        (Err
          (checkout-reason
            (& failure.error)
            failed
            (cancelled?)
            (>= (sockets.now-ms 0) deadline)))]
      [(Ok acquired)
        (set! (deref report) acquired.report)
        (match (inv.git-inventory-encode (& acquired.inventory))
          [(Ok encoded)
            (Ok (string.copy (& acquired.commit.hex)) acquired.raw encoded)]
          [(Err _) (Err (Inventory))])])))

(cfg
  test
  (define (package-git-refs-test-unavailable) : SystemDns
    (Loaded
      (resolver_config.ResolverConfigErr
        (resolver_config.ConfigError
          (resolver_config.ConfigExplicit)
          0
          0
          (resolver_config.ConfigUnavailable)
          5)))))

(cfg
  test
  (define (package-git-refs-test-error
    [snapshot : (& SystemDns)]
    [mirror : (& str)]) : String
    (match (resolve
      snapshot
      "https://github.com/a/b.git"
      mirror
      false
      "main"
      (lambda () : bool
        false))
      [(Ok _) "ok"]
      [(Err message) message])))

(test
  package-git-refs-literal-mirror-ignores-unavailable-system-resolver
  (let
    [snapshot : SystemDns (package-git-refs-test-unavailable)]
    (test.assert-true
      (!=
        (package-git-refs-test-error (& snapshot) "http://127.0.0.1:1")
        "could not load the system resolver")
      "IPv4 literal mirror consulted the system resolver")
    (test.assert-true
      (!=
        (package-git-refs-test-error (& snapshot) "http://[::1]:1")
        "could not load the system resolver")
      "IPv6 literal mirror consulted the system resolver")
    (test.assert-string-eq
      (& (package-git-refs-test-error (& snapshot) "https://example.invalid"))
      "could not load the system resolver"
      "named mirror did not report the unavailable system resolver")))

(test
  package-git-refs-checkout-deadline-stop-times-out
  (let
    [stopped : acquire.Error (acquire.Error.Cancelled)]
    [writer : acquire.Error
      (acquire.Error.Materialize (materialize.Error.Cancelled 0))]
    (test.assert-string-eq
      (&
        (checkout-message (checkout-reason (& stopped) (NotFailed) false true)))
      "timed out fetching the checkout"
      "an expired fetch reported a cancel")
    (test.assert-string-eq
      (& (checkout-message (checkout-reason (& writer) (NotFailed) false true)))
      "timed out fetching the checkout"
      "an expired checkout write reported a cancel")
    (test.assert-string-eq
      (& (checkout-message (checkout-reason (& writer) (NotFailed) true true)))
      "checkout cancelled"
      "a requested cancel reported a timeout")
    (test.assert-string-eq
      (&
        (checkout-message (checkout-reason (& stopped) (NotFailed) false false)))
      "checkout cancelled"
      "a stop before the deadline reported a timeout")))