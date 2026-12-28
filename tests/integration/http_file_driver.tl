(import stdlib.byte_buf as buf)
(import stdlib.io)
(import stdlib.io_core)
(import stdlib.iterator)
(import stdlib.net)
(import stdlib.net.http_body_source as source)
(import stdlib.net.http_client as client)
(import stdlib.net.http_types as http)
(import stdlib.net.resolver)
(import stdlib.net.resolver_query as query)
(import stdlib.net.url)
(import stdlib.atomic)
(import stdlib.test)

(define (fail-handle) : unit
  (unsafe
    (let
      [live : i64 0]
      (for [slot (iterator.range 1 io_core.io-file-handle-cap)]
        (when
          (=
            (atomic-load (ptr-offset (io_core.io-file-states-ptr) slot))
            io_core.io-file-open)
          (test.assert-i64-eq live 0 "single test handle")
          (set! live slot)))
      (test.assert-true (> live 0) "live file")
      (let
        [files (io_core.io-file-fds-ptr)]
        [fd (io_core.io-file-i64-ref files live)]
        (io_core.io-file-i64-set! files live -4096)
        (test.assert-i64-eq (io.platform-close fd) 0 "release displaced file")))))

(defenum Scenario
  (Exact)
  (Chunked)
  (Zero)
  (Early)
  (Cancel)
  (ReadFailure)
  (EncoderFailure)
  (WriteFailure)
  (Prime)
  (Stale))

(define control : atomic.AtomicI64Buffer
  (atomic.i64-buffer 4))

(define (writes) : i64
  (atomic.atomic-i64-load (& control) 0))

(define (faulted?) : bool
  (> (atomic.atomic-i64-load (& control) 1) 0))

(define (stale?) : bool
  (> (atomic.atomic-i64-load (& control) 2) 0))

(define (canceled? [mode : Scenario]) : bool
  (match mode
    [(Cancel) (> (writes) 0)]
    [_ false]))

(define (interpose [mode : Scenario] [host : net.NetAdapter] [tls? : bool]) : net.NetAdapter
  (net.NetAdapter
    host.context
    host.now-ms
    (lambda ([ctx : i64] [req : net.NetRequest] [buffer : buf.ByteBuf]) : net.NetReply
      (let
        [size buffer.len]
        [application? : bool false]
        (match req.operation
          [(Create) (atomic.atomic-i64-add! (& control) 3 1)]
          [(or (Read) (Peek))
            (when
              (or
                (stale?)
                (match mode
                  [(or (Cancel) (ReadFailure) (EncoderFailure) (WriteFailure))
                    (> (writes) 0)]
                  [(Chunked) (and (> (writes) 0) (< (writes) 3))]
                  [(Exact) (= (writes) 1)]
                  [_ false]))
              (return (net.NetReply (net.Blocked) buffer 1)))
            (when
              (and
                tls?
                (> (writes) 0)
                (match mode
                  [(Prime) true]
                  [_ false]))
              (set! buffer.len 1))]
          [(Write)
            (when
              (or
                (stale?)
                (match mode
                  [(WriteFailure) (> (writes) 0)]
                  [_ false]))
              (atomic.atomic-i64-store! (& control) 1 1)
              (return
                (net.NetReply
                  (net.Failed (net.error (net.ConnectionReset)))
                  buffer
                  1)))
            (set!
              application?
              (or
                (not tls?)
                (> (writes) 0)
                (and (> size 64) (= (cast (buf.ref (& buffer) 0) : i64) 23))))]
          [_ unit])
        (let
          [reply (host.dispatch ctx req buffer)]
          (set! reply.buffer.len size)
          (when
            application?
            (match (& reply.step)
              [(Data count _)
                (when
                  (= count size)
                  (atomic.atomic-i64-add! (& control) 0 1)
                  (when
                    (and
                      (= (writes) 1)
                      (match mode
                        [(ReadFailure) true]
                        [_ false]))
                    (fail-handle)
                    (atomic.atomic-i64-store! (& control) 1 1)))]
              [_ unit]))
          reply)))))

(define (send
  [http-client : (&mut client.HttpClient)]
  [state : (&mut resolver.Resolver)]
  [target : (& str)]
  [path : (& str)]
  [mode : Scenario]
  [tls? : bool]
  [cap : query.Capabilities]) : client.HttpClientResult
  (for [i (iterator.range 0 4)]
    (atomic.atomic-i64-store! (& control) i 0))
  (match mode
    [(Stale) (atomic.atomic-i64-store! (& control) 2 1)]
    [_ unit])
  (let
    [intent
      (match mode
        [(or (Chunked) (EncoderFailure))
          (http.HttpRequestBodyChunked (http.Http11ChunkedAuthorized))]
        [(or (Zero) (Prime) (Stale)) (http.HttpRequestBodyFixed 0)]
        [(Early) (http.HttpRequestBodyFixed 131072)]
        [_ (http.HttpRequestBodyFixed 3)])]
    [destination
      (match (url.parse-http-url target (url.default-url-limits))
        [(HttpUrlOk value) value]
        [_ (io.panic "file URL")])]
    [limits (source.default-source-limits)]
    (set! limits.max-fill-bytes 31)
    (match (client.client-request
      http-client
      (http.HttpMethod (buf.from-string "GET"))
      destination
      (& (http.headers-empty))
      intent)
      [(HttpClientRequestOk request)
        (client.client-send-file!
          http-client
          state
          request
          path
          limits
          (query.Capabilities
            (interpose mode cap.transport tls?)
            cap.entropy
            (lambda () : bool
              (canceled? mode))))]
      [_ (io.panic "file request rejected")])))

(define (progress [mode : Scenario] [value : client.HttpClientProgress]) : source.HttpBodySourceCounts
  (test.assert-i64-eq value.stale-retries 0 "no stale retry")
  (test.assert-i64-eq value.auth-attempts 0 "no credential retry")
  (test.assert-i64-eq value.redirects 0 "no redirect")
  (match value.one-shot
    [(SourceReport report)
      (test.assert-i64-eq report.counts.closes 1 "one file close")
      (test.assert-true
        (match report.close
          [(HttpBodyClosed)
            (not
              (match mode
                [(ReadFailure) true]
                [_ false]))]
          [(HttpBodyFileCloseError _)
            (and
              (faulted?)
              (match mode
                [(ReadFailure) true]
                [_ false]))]
          [_ false])
        "separate file close status")
      report.counts]
    [_ (io.panic "file report missing")]))

(define (expect-failure
  [http-client : (&mut client.HttpClient)]
  [result : client.HttpClientResult]
  [mode : Scenario]) : unit
  (match result
    [(HttpClientOk response)
      (client.response-abandon! http-client response)
      (io.panic "failed file transfer accepted")]
    [(HttpClientFailed error)
      (let
        [counts (progress mode error.progress)]
        (test.assert-i64-eq
          counts.finalizes
          (match mode
            [(EncoderFailure) 1]
            [_ 0])
          "only the terminal frame fails after finish")
        (test.assert-i64-eq
          counts.produced
          (match mode
            [(or (EncoderFailure) (WriteFailure)) 3]
            [_ 0])
          "file progress")
        (test.assert-i64-eq
          counts.fills
          (match mode
            [(or (Cancel) (Stale)) 0]
            [(EncoderFailure) 2]
            [_ 1])
          "file reads")
        (test.assert-true
          (match error.failure
            [(ClientPoolFailed (PoolProtocolError _ detail))
              (match detail.cause
                [(HttpExchangeSourceError (HttpBodyFileReadError _))
                  (match mode
                    [(ReadFailure) (faulted?)]
                    [_ false])]
                [(HttpExchangeRequestBodyError _)
                  (match mode
                    [(EncoderFailure) true]
                    [_ false])]
                [_ false])]
            [(ClientPoolFailed (PoolTransportError _))
              (match mode
                [(Cancel) (canceled? mode)]
                [(WriteFailure) (faulted?)]
                [(Stale)
                  (and (faulted?) (= (atomic.atomic-i64-load (& control) 3) 0))]
                [_ false])]
            [_ false])
          "file primary failure")
        (test.assert-i64-eq
          (client.client-pool-stats http-client).idle
          0
          "no idle failed connection"))]))

(define (drain
  [http-client : (&mut client.HttpClient)]
  [response : client.HttpClientResponse]
  [cap : query.Capabilities]) : unit
  (let
    [buffer (buf.from-string "........")]
    (match (client.response-read!
      http-client
      response
      (buf.as-mut-bytes (&mut buffer))
      cap)
      [(ClientReadData _ next) (drain http-client next cap)]
      [(ClientReadComplete done)
        (test.assert-true done.pooled? "primed connection")]
      [_ (io.panic "prime failed")])))

(define (failures
  [cfg : client.HttpClientConfig]
  [state : (&mut resolver.Resolver)]
  [target : (& str)]
  [path : (& str)]
  [tls? : bool]
  [cap : query.Capabilities]) : unit
  (set! cfg.upload.max-overhead-bytes 5)
  (match (client.client-new cfg)
    [(HttpClientRejected _) (io.panic "file client rejected")]
    [(HttpClientReady instance)
      (with
        ([http-client instance client.client-close])
        (io.write-file path (buf.str-as-bytes "abc"))
        (for [mode
          (array (ReadFailure) (EncoderFailure) (WriteFailure) (Cancel))]
          (let
            [result (send (&mut http-client) state target path mode tls? cap)]
            (expect-failure (&mut http-client) result mode)))
        (io.write-file path (buf.str-as-bytes ""))
        (match (send (&mut http-client) state target path (Prime) tls? cap)
          [(HttpClientOk response)
            (test.assert-i64-eq
              (progress (Prime) (client.response-progress (& response))).finalizes
              1
              "prime finished")
            (drain (&mut http-client) response cap)]
          [_ (io.panic "prime upload")])
        (let
          [result (send (&mut http-client) state target path (Stale) tls? cap)]
          (expect-failure (&mut http-client) result (Stale))))]))