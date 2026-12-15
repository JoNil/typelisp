;; One inactive package pin. Discovery and ls-refs share a deadline, DNS
;; snapshot and verified TLS session. The caller owns a scratch arena for this
;; entire operation. Only the selected hex ID or a closed error escapes it.
(import git_http_transport_core as gh)
(import git_object_core as git)
(import git_protocol_core as proto)
(import package_dep_core as dep)
(import stdlib.byte_buf)
(cfg test (import stdlib.test))
(import stdlib.clone)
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

(defenum Connection
  (:cleanup drop-connection)
  (:must-use)
  (Open exchange.HttpExchangeConnection (:owned))
  (Failed String))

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
              "could not resolve the remote host"]
            [(or (TlsTrustUnavailable) (TlsUntrusted) (TlsIdentityMismatch)
                 (TlsCertificateInvalid))
              "failed TLS certificate verification"]
            [(TlsHandshakeFailed) "failed the TLS handshake"]
            [(TimedOut) "timed out connecting to the remote"]
            [_ "could not connect to the remote"]))])))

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
    [config
      (match (& repository.host)
        [(UrlHostName _)
          (match snapshot
            [(Loaded data) (resolver_config.clone-resolver-config-result data)]
            [(Unloaded) (return (Err "could not load the system resolver"))])]
        [_
          (match (resolver_config.parse-hosts (byte_buf.str-as-bytes ""))
            [(HostsSnapshotOk hosts)
              (resolver_config.ResolverConfigOk
                (resolver_config.from-hosts hosts))]
            [(HostsSnapshotErr error) (resolver_config.ResolverConfigErr error)])])]
    [dns
      (match (resolver.open config 0)
        [(OpenFailed _) (return (Err "could not load the system resolver"))]
        [(Opened state) state])]
    [tls
      (connector.tls-session
        (connector.HttpTlsVerified (connector.tls-profile-system)))]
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
          [(Failed message) (return (Err message))]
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
              [(Failed message)
                (gh.git-http-abandon transport)
                (return (Err message))]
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

(define (resolve
  [snapshot : (& SystemDns)]
  [remote : (& str)]
  [mirror : (& str)]
  [tag? : bool]
  [value : (& str)]
  [cancelled? : (-> bool)]) : ResultCommit
  (let
    [name
      (string.concat3-borrowed
        (if tag?
          "refs/tags/"
          "refs/heads/")
        value
        "")]
    [start (- (string.string-length (& dep.package-dep-github-prefix)) 1)]
    (unless
      (and
        (string.is-string-prefix-at remote (& dep.package-dep-github-prefix) 0)
        (git.git-object-refname-valid? (& name) false)
        (proto.git-protocol-ref-prefix-valid? (& name)))
      (return (Err "has an invalid GitHub ref")))
    (let
      [target
        (if (string.eq mirror "")
          (string.copy remote)
          (str_cat.str-cat
            (string.copy mirror)
            (string.substring
              remote
              start
              (- (string.string-length remote) start))))]
      (match (url.parse-http-url (& target) (url.default-url-limits))
        [(HttpUrlErr _) (Err "has an invalid GitHub URL")]
        [(HttpUrlOk repository)
          (listing
            snapshot
            (& repository)
            (& name)
            (connector.saturating-add-ms (sockets.now-ms 0) 60000)
            cancelled?)]))))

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