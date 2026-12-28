;; Native GitHub smart HTTP(S) for package pins: the ref of an inactive pin,
;; and the verified checkout of an active one. Every connection of one
;; operation shares its time budget, DNS snapshot and verified TLS session. The
;; caller owns a scratch arena for the entire operation. Only hex IDs, the
;; verified commit object, the encoded inventory, a bounded report and a
;; closed error escape it.
(import git_acquire_core as acquire)
(import git_acquire_http_core as acquire_http)
(import git_checkout_materialize_core as materialize)
(import git_checkout_plan_core as plan)
(import git_http_transport_core as gh)
(import git_object_core as git)
(import git_protocol_core as proto)
(import package_git_remote as git_remote)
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
  (ConnectCancelled)
  (Unreachable))

(define (connect-message [failure : (& ConnectFailure)]) : String
  (match failure
    [(Unresolved) "could not resolve the remote host"]
    [(Untrusted) "failed TLS certificate verification"]
    [(Handshake) "failed the TLS handshake"]
    [(ConnectTimedOut) "timed out connecting to the remote"]
    [(ConnectCancelled) "ref listing cancelled"]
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
  [adapter : (& net.NetAdapter)]
  [deadline : i64]
  [limits : net.NetLimits]) : Connection
  (let
    [config (connector.default-connector-config)]
    (set! config.deadlines.overall (connector.HttpOverallAbsoluteMs deadline))
    (match (connector.connect-origin-tls!
      dns
      origin
      config
      tls
      (resolver_socket.capabilities adapter limits.canceled))
      [(HttpConnectOk stream)
        (let
          [connected : connector.HttpConnectedStream stream]
          (connector.connected-stream-set-limits! (&mut connected) limits)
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
            [(Canceled) (ConnectCancelled)]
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
    [io (net.NetLimits (net.Deadline deadline) cancelled? 1024)]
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
        (match (connect
          (&mut dns)
          (&mut tls)
          (& origin)
          (& (sockets.adapter))
          deadline
          io)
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
              (& (sockets.adapter))
              deadline
              io)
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

;; The repository REMOTE names, or a GitHub remote's path under MIRROR.
;; Non-GitHub remotes connect directly to their normalized origin.
(define (repository-target [remote : (& str)] [mirror : (& str)]) : String
  (let
    [start
      (- (string.string-length (& git_remote.package-dep-github-prefix)) 1)]
    (cond
      [(not (git_remote.git-remote? remote)) ""]
      [(and (git_remote.github-remote? remote) (not (string.eq mirror "")))
        (str_cat.str-cat
          (string.copy mirror)
          (string.substring
            remote
            start
            (- (string.string-length remote) start)))]
      [else (string.copy remote)])))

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
(define checkout-idle-ms : i64
  600000)

;; Only this operation's callbacks touch the budget, synchronously. Latch
;; the cause at the poll that stopped work: pack and rooted callbacks have
;; only a boolean return, and a cancellation need not remain asserted.
(defstruct CheckoutBudget
  (deadline i64)
  (wire i64)
  (control exchange.HttpExchangeControl))

;; Wire is the transport's monotonic byte total. A repeated readiness poll
;; (including Advance) or an unchanged total never changes the deadline.
(defenum Checkpoint
  (Poll)
  (TightPoll)
  (Progress)
  (WriterAdvanced)
  (Wire i64))

(unsafe
  (define (checkout-control!
    [budget : (MutPtr CheckoutBudget)]
    [now : i64]
    [cancelled : bool]
    [at : Checkpoint]) : CheckoutBudget
    (unsafe
      (when
        (= (deref budget).control (HttpExchangeContinue))
        (cond
          [cancelled (set! (deref budget).control (HttpExchangeCancel))]
          [(or (< now 0) (>= now (deref budget).deadline))
            (set! (deref budget).control (HttpExchangeTimeout))]
          [(match at
              [(or (Poll) (TightPoll)) false]
              [(or (Progress) (WriterAdvanced)) true]
              [(Wire bytes)
                (let
                  [previous (deref budget).wire]
                  (set! (deref budget).wire bytes)
                  (> bytes previous))])
            (set!
              (deref budget).deadline
              (connector.saturating-add-ms now checkout-idle-ms))]
          [else unit]))
      (ptr-read budget))))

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

;; Recover the typed stop even when a nested operation reported a generic
;; I/O, pack, lookup or filesystem failure through its boolean poll.
(define (checkout-error
  [error : acquire.Error]
  [control : exchange.HttpExchangeControl]
  [failed : (& ConnectFailure)]) : acquire.Error
  (match control
    [(HttpExchangeCancel) (Cancelled)]
    [(HttpExchangeTimeout) (Transport (TimedOut))]
    [(HttpExchangeContinue)
      (match failed
        [(ConnectCancelled) (Cancelled)]
        [(ConnectTimedOut) (Transport (TimedOut))]
        [_ error])]))

;; Classify the stop that checkout-error recovered. Only a failed dial's
;; generic I/O or refusal names the connect failure.
(define (checkout-reason [error : (& acquire.Error)] [failed : ConnectFailure]) : Reason
  (match error
    [(or (Cancelled) (Materialize (Cancelled _)) (Pack (Cancelled)))
      (Cancelled)]
    [(Transport fault)
      (match fault
        [(or (Io) (Refused))
          (match failed
            [(NotFailed) (Transport fault)]
            [_ (Connect failed)])]
        [_ (Transport fault)])]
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

;; Every socket request can carry a cancellation closure borrowing the
;; checkout's stack budget. Only adapters obeying this contract may see it.
(defstruct CheckoutSockets
  (adapter net.NetAdapter (:opaque)))

;; The adapter must consume every request (including Create) synchronously
;; on the calling thread. It must neither retain nor publish the request,
;; its limits or its cancellation callback, and may call the callback only
;; during that dispatch. The adapter's own state must outlive the checkout.
(unsafe
  (define (checkout-sockets [adapter : net.NetAdapter]) : CheckoutSockets
    (CheckoutSockets adapter)))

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
  [network : (& pool CheckoutSockets)]
  [check : (-> Checkpoint CheckoutBudget)]
  [report : (&mut acquire.Report)]
  [observe : (-> acquire.Event unit)]) : acquire.ResultVerified
  (let
    [adapter : (& pool net.NetAdapter) (& network.adapter)]
    [adapter-at : (Ptr net.NetAdapter)
      (unsafe
        (ptr-read (ptr-cast (ptr-addr-of adapter) : (Ptr (Ptr net.NetAdapter)))))]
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
    ;; Take the stop reason and deadline from one typed checkpoint. A separate
    ;; zero-argument deadline callback would bring unrelated callbacks into
    ;; the prebuilt interface's arena checks. Established streams still probe
    ;; the live budget inside blocking reads and writes.
    [stop?
      (lambda () : bool
        (!= (check (Poll)).control (HttpExchangeContinue)))]
    [link
      (acquire_http.Link
        repository
        (gh.git-http-default-limits)
        (lambda () : acquire_http.Connection
          (let
            [dial (check (Poll))]
            (unless
              (= dial.control (HttpExchangeContinue))
              (return (acquire_http.Unavailable)))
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
                (ptr-read
                  (ptr-cast
                    (ptr-addr-of adapter-at)
                    : (Ptr (& pool net.NetAdapter))))
                dial.deadline
                (net.NetLimits (net.NoDeadline) stop? 1024)))
              [(Open connection)
                (check (Progress))
                (acquire_http.Open connection)]
              [(Failed reason)
                (unsafe
                  (set!
                    (deref
                      (ptr-read
                        (ptr-cast
                          (ptr-addr-of failed-at)
                          : (Ptr (&mut pool ConnectFailure)))))
                    reason))
                (acquire_http.Unavailable)])))
        (lambda ([_interest : exchange.HttpExchangeInterest] [wire : i64]) : exchange.HttpExchangeControl
          (check (Wire wire)).control)
        (lambda () : bool
          (= (check (TightPoll)).control (HttpExchangeContinue))))]
    (acquire_http.fetch link request report observe)))

;; One active package pin, fetched fresh and verified natively: its commit's
;; tree is written through STAGE, which the caller's cache transaction owns,
;; admits and publishes. POLL stops both the exchange and the checkout.
;; The server alone decides whether it serves an exact ID. There is no
;; retry, weaker request or fallback.
(define (checkout!
  [snapshot : (& SystemDns)]
  [remote : (& str)]
  [mirror : (& str)]
  [kind : acquire.RefKind]
  [value : (& str)]
  [stage : (& live rooted.Directory)]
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
    (checkout-pin!
      snapshot
      repository
      pin
      stage
      ;; Keep cancellation and time together on the writer's Poll signature.
      ;; The prebuilt interface then checks only checkout polls in the
      ;; writer's scratch scopes, without pulling in unrelated clocks.
      (lambda ([at : materialize.Poll]) : (Tuple bool i64)
        (tuple (poll at) (sockets.now-ms 0)))
      ;; Linux keeps only its descriptor table and Windows uses the Winsock
      ;; table. Both dispatch synchronously and neither saves NetRequest.
      (lambda () : CheckoutSockets
        (CheckoutSockets (sockets.adapter)))
      report
      observe)))

(define (checkout-pin!
  [snapshot : (& SystemDns)]
  [repository : url.HttpUrl]
  [pin : git.GitRevSelector]
  [stage : (& live rooted.Directory)]
  [poll : (-> materialize.Poll (Tuple bool i64))]
  [open-sockets : (-> CheckoutSockets)]
  [report : (&mut acquire.Report)]
  [observe : (-> acquire.Event unit)]) : ResultCheckout
  (let
    [dns
      (match (open-dns snapshot (& repository))
        [(Unavailable) (return (Err (Resolver)))]
        [(Ready state) state])]
    [tls (verified-tls)]
    [failed : ConnectFailure (NotFailed)]
    [origin (url.http-url-origin (& repository))]
    [network (open-sockets)]
    [budget
      (CheckoutBudget
        (connector.saturating-add-ms
          (network.adapter.now-ms network.adapter.context)
          checkout-idle-ms)
        0
        (HttpExchangeContinue))]
    ;; The callbacks borrow this stack slot only until fetch and staging
    ;; return. No callback or pointer is retained by the caller's stage.
    [cell
      (unsafe
        (ptr-addr-of budget))]
    [polls : (Array i64 2) (array 0 0)]
    [p
      (unsafe
        (ptr->int (__tl_array-data polls)))]
    [check
      (lambda ([at : Checkpoint]) : CheckoutBudget
        (unsafe
          (let
            [slot : (MutPtr i64) (int->ptr p : (MutPtr i64))]
            [n (ptr-read slot)]
            [sample : (Tuple bool i64)
              (if (match at
                [(TightPoll) (!= (bit-and n 63) 0)]
                [_ false])
                (begin
                  (ptr-write! slot (+ n 1))
                  (tuple false (ptr-read (ptr-offset slot 1))))
                (let
                  [got
                    (poll
                      (match at
                        [(WriterAdvanced) materialize.Advanced]
                        [_ materialize.Polled]))]
                  (ptr-write! slot 1)
                  (ptr-write! (ptr-offset slot 1) (tuple-ref got 1))
                  got))]
            (checkout-control!
              cell
              (tuple-ref sample 1)
              (tuple-ref sample 0)
              at))))]
    [emit
      (lambda ([event : acquire.Event]) : unit
        (check (Progress))
        (observe event))]
    [fetched
      (fetch-through
        (&mut dns)
        (&mut tls)
        (&mut failed)
        (& origin)
        repository
        (acquire.Request pin (acquire.Any) (acquire.default-limits))
        (& network)
        check
        report
        emit)]
    (match (acquire.fetch-checkout!
      fetched
      (deref report)
      (plan.v1-limits)
      (materialize.Options false)
      stage
      (lambda ([at : materialize.Poll]) : bool
        (!=
          (check
            (if (= at (Advanced))
              (WriterAdvanced)
              (TightPoll))).control
          (HttpExchangeContinue)))
      emit)
      [(Err failure)
        (set! (deref report) failure.report)
        (Err
          (checkout-reason
            (& (checkout-error failure.error budget.control (& failed)))
            failed))]
      [(Ok acquired)
        (set! (deref report) acquired.report)
        (Ok (string.copy (& acquired.commit.hex)) acquired.raw acquired.encoded)])))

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
  package-git-refs-checkout-idle-boundary
  (let
    [budget (CheckoutBudget 600000 0 (exchange.HttpExchangeContinue))]
    [cell
      (unsafe
        (ptr-addr-of budget))]
    (unsafe
      (checkout-control! cell 599999 false (Wire 10))
      (checkout-control! cell 600000 false (Wire 10))
      (checkout-control! cell 800000 false (Poll))
      (checkout-control! cell 900000 false (Wire 10))
      (test.assert-i64-eq
        budget.deadline
        1199999
        "only new wire bytes renew the budget")
      (test.assert-true
        (=
          (checkout-control! cell 1199998 false (Wire 11)).control
          (HttpExchangeContinue))
        "new wire bytes before expiry renew the budget")
      (test.assert-true
        (=
          (checkout-control! cell 1799998 false (Progress)).control
          (HttpExchangeTimeout))
        "late progress cannot revive an expired checkout")
      (test.assert-true
        (=
          (checkout-control! cell 1799999 false (Poll)).control
          (HttpExchangeTimeout))
        "a timeout stays latched"))))

(test
  package-git-refs-checkout-stop-reason
  (let
    [budget (CheckoutBudget 600000 0 (exchange.HttpExchangeContinue))]
    [cell
      (unsafe
        (ptr-addr-of budget))]
    [failed : ConnectFailure (NotFailed)]
    [writer : acquire.Error
      (acquire.Error.Materialize (materialize.Error.Cancelled 0))]
    (unsafe
      (checkout-control! cell 600000 true (Progress))
      (checkout-control! cell 600001 false (Poll)))
    (test.assert-true
      (match (checkout-error writer budget.control (& failed))
        [(Cancelled) true]
        [_ false])
      "one explicit cancel wins even at expiry")
    (test.assert-true
      (match (checkout-error
        (acquire.Error.Pack (Cancelled))
        (HttpExchangeTimeout)
        (& failed))
        [(Transport (TimedOut)) true]
        [_ false])
      "an expired pack checkpoint is a timeout")
    (test.assert-true
      (match (checkout-error
        (acquire.Error.Materialize
          (materialize.Filesystem
            0
            (FinishFile)
            (rooted.Status (Cancelled) (Ok))))
        (HttpExchangeTimeout)
        (& failed))
        [(Transport (TimedOut)) true]
        [_ false])
      "rooted cancellation preserves timeout")
    (test.assert-string-eq
      (&
        (checkout-message
          (checkout-reason
            (& (checkout-error (Cancelled) (HttpExchangeContinue) (& failed)))
            failed)))
      "checkout cancelled"
      "a stop before the deadline reported a timeout")))

(test
  package-git-refs-general-remote-targets
  (let
    [snapshot : SystemDns (package-git-refs-test-unavailable)]
    ;; GitHub mirror applies to GitHub remotes only.
    (test.assert-string-eq
      (& (repository-target "https://github.com/a/b.git" "http://127.0.0.1:9"))
      "http://127.0.0.1:9/a/b.git"
      "GitHub mirror must rewrite github.com remotes")
    (test.assert-string-eq
      (&
        (repository-target
          "https://git.example.test:8443/team/lib.git"
          "http://127.0.0.1:9"))
      "https://git.example.test:8443/team/lib.git"
      "GitHub mirror must not rewrite non-GitHub remotes")
    ;; Loopback http:// is rejected by default (strict https://) and localhost is always rejected.
    (test.assert-string-eq
      (& (repository-target "http://127.0.0.1:8080/team/lib.git" ""))
      ""
      "loopback IPv4 http remote must be rejected without explicit opt-in")
    (test.assert-string-eq
      (& (repository-target "http://[::1]:8080/team/lib.git" ""))
      ""
      "loopback IPv6 http remote must be rejected without explicit opt-in")
    (test.assert-string-eq
      (& (repository-target "http://localhost:8080/team/lib.git" ""))
      ""
      "localhost http remote must be rejected")
    (git_remote.set-git-remote-loopback-http! true)
    (test.assert-string-eq
      (& (repository-target "http://127.0.0.1:8080/team/lib.git" ""))
      "http://127.0.0.1:8080/team/lib.git"
      "loopback IPv4 http remote must be accepted when opted in")
    (test.assert-string-eq
      (& (repository-target "http://[::1]:8080/team/lib.git" ""))
      "http://[::1]:8080/team/lib.git"
      "loopback IPv6 http remote must be accepted when opted in")
    (test.assert-string-eq
      (& (repository-target "http://localhost:8080/team/lib.git" ""))
      ""
      "localhost http remote must remain rejected even when loopback opt-in is enabled")
    ;; Reject non-loopback http://, credentials, and unnormalized URLs.
    (test.assert-string-eq
      (& (repository-target "http://git.example.test/team/lib.git" ""))
      ""
      "non-loopback http remote must be rejected")
    (test.assert-string-eq
      (&
        (repository-target "https://user:pass@git.example.test/team/lib.git" ""))
      ""
      "credentialed remote must be rejected")
    (test.assert-string-eq
      (& (repository-target "https://GIT.EXAMPLE.TEST/team/lib.git" ""))
      ""
      "unnormalized uppercase host must be rejected")
    ;; Direct loopback IP skips system resolver; non-GitHub DNS host consults it.
    (test.assert-true
      (!=
        (match (resolve
          (& snapshot)
          "http://127.0.0.1:1/team/lib.git"
          ""
          false
          "main"
          (lambda () : bool
            false))
          [(Ok _) "ok"]
          [(Err message) message])
        "could not load the system resolver")
      "direct IPv4 loopback remote consulted the system resolver")
    (git_remote.set-git-remote-loopback-http! false)
    (test.assert-string-eq
      (&
        (match (resolve
          (& snapshot)
          "https://git.example.test:8443/team/lib.git"
          ""
          false
          "main"
          (lambda () : bool
            false))
          [(Ok _) "ok"]
          [(Err message) message]))
      "could not load the system resolver"
      "non-GitHub HTTPS host did not consult the system resolver")))