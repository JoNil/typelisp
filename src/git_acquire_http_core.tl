;; The coordinator's session over smart HTTP(S) (#7079). The caller supplies
;; connections to the repository's origin and answers readiness waits; the
;; coordinator sees only the session's events. Failures keep closed reason
;; codes and drop every URL, header and server byte.
(import git_acquire_core as acquire)
(import git_http_transport_core as gh)
(import git_protocol_core as proto)
(import stdlib.clone)
(import stdlib.net.http_exchange as exchange)
(import stdlib.net.url)

(defenum Connection
  (:cleanup drop-connection)
  (:must-use)
  (Open exchange.HttpExchangeConnection (:owned))
  (Unavailable))

(defstruct Link
  (repository url.HttpUrl)
  (limits gh.GitHttpLimits)
  ;; A fresh connection to the repository's origin: the first one, and one
  ;; whenever a response closed the connection the next request needs.
  (connect (-> Connection))
  ;; Answer one readiness wait given this exchange's cumulative wire bytes.
  (wait (-> exchange.HttpExchangeInterest i64 exchange.HttpExchangeControl))
  ;; Polled between session events and inside pack ingestion.
  (keep-going (-> bool)))

(define (fault [error : gh.GitHttpError]) : acquire.Error
  (match error
    [(GitHttpInvalidEndpoint) (Transport (Refused))]
    [(GitHttpInvalidLimits) (InvalidLimits)]
    [(GitHttpRequestRejected _) (Transport (Framing))]
    [(GitHttpRequestLimit) (RequestLimit)]
    [(GitHttpRedirect _ _) (Transport (Redirect))]
    [(GitHttpAuthentication _ _) (Transport (Authentication))]
    [(GitHttpStatus _ _) (Transport (HttpStatus))]
    [(GitHttpMediaType _) (Transport (Framing))]
    [(GitHttpServicePreamble) (Transport (Framing))]
    [(GitHttpTrailingResponse) (Protocol (TrailingBytes))]
    [(GitHttpBodyLimit _) (WireLimit)]
    [(GitHttpCancelled _) (Cancelled)]
    [(GitHttpTimedOut _) (Transport (TimedOut))]
    [(GitHttpFaulted _ _) (Transport (Io))]
    [(GitHttpProtocol _ error) (Protocol error)]
    [(GitHttpRemoteFailed _) (Remote)]))

(define (next [link : (& Link)] [transport : gh.GitHttpTransport]) : gh.GitHttpStep
  (gh.git-http-step
    transport
    (if (link.keep-going)
      (exchange.HttpExchangeContinue)
      (exchange.HttpExchangeCancel))))

(define (wait
  [link : (& Link)]
  [interest : exchange.HttpExchangeInterest]
  [transport : gh.GitHttpTransport]) : gh.GitHttpStep
  (let
    [control (link.wait interest (gh.git-http-wire-bytes (& transport)))]
    (gh.git-http-step transport control)))

(define (stop [transport : gh.GitHttpTransport] [error : acquire.Error]) : acquire.ResultVerified
  (gh.git-http-abandon transport)
  (Err error))

(define (connect [link : (& Link)] [transport : gh.GitHttpTransport]) : gh.GitHttpStep
  (match (link.connect)
    [(Open connection) (gh.git-http-connect transport connection)]
    [(Unavailable)
      (gh.git-http-abandon transport)
      (gh.GitHttpFailed
        (gh.GitHttpFaulted (gh.GitHttpUploadPack) (gh.GitHttpFaultIo)))]))

;; Planning completes between two HTTP steps. Observe it even when the
;; server rejects the want without sending a shallow boundary or pack.
(define (planned!
  [fetch : (&mut acquire.Fetch)]
  [step : (& gh.GitHttpStep)]
  [report : (&mut acquire.Report)]
  [observe : (-> acquire.Event unit)]) : acquire.Status
  (match report.negotiation
    [(Agreed _) (return (Ok))]
    [(Pending) unit])
  (match step
    [(or (GitHttpWait _ transport) (GitHttpNeedConnection transport)
         (GitHttpPack _ transport) (GitHttpShallow _ transport)
         (GitHttpProgress _ transport))
      (let
        [facts (proto.git-session-facts (gh.git-http-session transport))]
        (if (= facts.want-count 0)
          (Ok)
          (acquire.planned! fetch (& facts) report observe)))]
    [_ (Ok)]))

;; From the selected want to the verified store.
(define (receive
  [link : (& Link)]
  [first : gh.GitHttpStep]
  [fetch : acquire.Fetch]
  [limits : (& acquire.Limits)]
  [report : (&mut acquire.Report)]
  [observe : (-> acquire.Event unit)]) : acquire.ResultVerified
  (let
    [step : gh.GitHttpStep first]
    [open : acquire.Fetch fetch]
    (while true
      (match (planned! (&mut open) (& step) report observe)
        [(Err error)
          (gh.git-http-drop-step step)
          (return (Err error))]
        [(Ok) unit])
      (match step
        [(GitHttpWait interest transport)
          (set! step (wait link interest transport))]
        [(GitHttpNeedConnection transport) (set! step (connect link transport))]
        [(GitHttpNeedWants transport)
          (set!
            step
            (gh.git-http-want transport (acquire.fetch-wants (& open))))]
        [(GitHttpPack bytes transport)
          (match (acquire.pack! (&mut open) (& bytes) link.keep-going report)
            [(Err error) (return (stop transport error))]
            [(Ok) (set! step (next link transport))])]
        [(GitHttpShallow id transport)
          (match (acquire.shallow! (&mut open) id)
            [(Err error) (return (stop transport error))]
            [(Ok) (set! step (next link transport))])]
        [(GitHttpProgress _ transport) (set! step (next link transport))]
        [(GitHttpRefs _ transport)
          (return (stop transport (Protocol (UnexpectedPacket))))]
        [(GitHttpComplete facts disposition)
          (match disposition
            [(HttpExchangeReusable connection)
              (exchange.exchange-close connection)]
            [(HttpExchangeClosed) unit])
          (return
            (acquire.complete
              open
              (& facts)
              limits
              link.keep-going
              report
              observe))]
        [(GitHttpFailed error) (return (Err (fault error)))]))
    (gh.git-http-drop-step step)
    (Err (Cancelled))))

;; Keep the stricter link and request bounds: each POST is bounded by both
;; `max-request-bytes`, and cumulative response-body wire bytes by the link's
;; own cap and the coordinator's `max-wire-bytes`.
(define (fetch-limits
  [link : (& link gh.GitHttpLimits)]
  [request : (& request acquire.Request)]) : gh.GitHttpLimits
  (let
    [asked : (& request acquire.Limits) (& request.limits)]
    (gh.GitHttpLimits
      (clone.deep link.exchange)
      (clone.deep link.upload)
      (if (< link.max-request-bytes asked.max-request-bytes)
        link.max-request-bytes
        asked.max-request-bytes)
      link.max-discovery-bytes
      link.max-response-bytes
      (if (< link.max-body-wire-bytes asked.max-wire-bytes)
        link.max-body-wire-bytes
        asked.max-wire-bytes))))

;; One fresh fetch: discovery, the ls-refs listing and the exact-want fetch.
(define (fetch
  [link : Link]
  [request : acquire.Request]
  [report : (&mut acquire.Report)]
  [observe : (-> acquire.Event unit)]) : acquire.ResultVerified
  (let
    [session (try (acquire.new-session (& request)))]
    [endpoint
      (match (gh.git-http-endpoint (& link.repository))
        [(Ok endpoint) endpoint]
        [(Err) (return (Err (Transport (Refused))))])]
    [limits : gh.GitHttpLimits (fetch-limits (& link.limits) (& request))]
    [step : gh.GitHttpStep
      (match (link.connect)
        [(Open connection)
          (gh.git-http-start endpoint session limits connection)]
        [(Unavailable) (return (Err (Transport (Refused))))])]
    (while true
      (match step
        [(GitHttpWait interest transport)
          (set! step (wait (& link) interest transport))]
        [(GitHttpNeedConnection transport)
          (set! step (connect (& link) transport))]
        [(GitHttpProgress _ transport) (set! step (next (& link) transport))]
        [(GitHttpRefs refs transport)
          (let
            [listed (gh.git-http-session (& transport))]
            (match (acquire.open
              (& request)
              request.limits.pack
              (& listed.advert)
              (& refs)
              report
              observe)
              [(Err error) (return (stop transport error))]
              [(Ok fetch)
                (return
                  (receive
                    (& link)
                    (next (& link) transport)
                    fetch
                    (& request.limits)
                    report
                    observe))]))]
        [(GitHttpFailed error) (return (Err (fault error)))]
        [(GitHttpPack _ transport)
          (return (stop transport (Protocol (UnexpectedPacket))))]
        [(GitHttpShallow _ transport)
          (return (stop transport (Protocol (UnexpectedPacket))))]
        [(GitHttpNeedWants transport)
          (return (stop transport (Protocol (UnexpectedPacket))))]
        [(GitHttpComplete _ disposition)
          (match disposition
            [(HttpExchangeReusable connection)
              (exchange.exchange-close connection)]
            [(HttpExchangeClosed) unit])
          (return (Err (Protocol (UnexpectedPacket))))]))
    (gh.git-http-drop-step step)
    (Err (Cancelled))))