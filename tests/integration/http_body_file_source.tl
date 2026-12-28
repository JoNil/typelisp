(import stdlib.byte_buf as buf)
(import stdlib.fs)
(import stdlib.io)
(import http_file_driver as file_driver)
(import stdlib.iterator)
(import stdlib.profile)
(import stdlib.string)
(import stdlib.net.http_auth_wire as wire)
(import stdlib.net.http_body_encode as encode)
(import stdlib.net.http_body_source as body)
(import stdlib.net.http_exchange as exchange)
(import stdlib.net.http_origin_auth as auth)
(import stdlib.net.http_pool as pool)
(import stdlib.net.http_redirect as redirect)
(import stdlib.net.http_redirect_chain as chain)
(import stdlib.net.http_trailer_policy as policy)
(import stdlib.net.http_types as http)
(import stdlib.net.url)
(import stdlib.test)

(define (descriptor
  [plan : (& input http.HttpRequestBodyPlan)]
  [limits : body.HttpBodySourceLimits]) : (body.HttpBodyDescriptor input)
  (body.body-descriptor plan limits (http.HttpHeaderSensitive)))

(define (ready
  [path : (& str)]
  [plan : (& input http.HttpRequestBodyPlan)]
  [limits : body.HttpBodySourceLimits]) : (body.HttpBodySource input)
  (match (body.body-file
    path
    (descriptor plan limits)
    (& (encode.default-request-body-limits)))
    [(HttpBodyFileReady attempt _) attempt]
    [(HttpBodyFileRejected _) (io.panic "file rejected")]))

(define (zero [path : (& str)] [empty? : bool]) : unit
  (let
    [plan (http.HttpRequestPlanFixed 0)]
    [intent (http.HttpRequestBodyFixed 0)]
    [limits (body.default-source-limits)]
    [output (buf.from-string "dirty")]
    (set! limits.max-bytes 0)
    (set! limits.max-fill-calls 1)
    (match (body.body-file
      path
      (descriptor (& plan) limits)
      (& (encode.default-request-body-limits)))
      [(HttpBodyFileRejected _) (io.panic "zero rejected")]
      [(HttpBodyFileReady attempt capability)
        (let
          [descriptor (body.source-descriptor (& attempt))]
          [origin (body.body-source-origin (& attempt))]
          (test.assert-true
            (not (pool.capability-replayable? (& capability)))
            "zero file stays one shot")
          (test.assert-true
            (pool.source-matches-capability-and-intent?
              (& descriptor)
              origin
              (& intent)
              (& capability))
            "file accepted")
          (test.assert-true
            (not
              (pool.source-matches-capability-and-intent?
                (& descriptor)
                origin
                (& intent)
                (& (body.HttpBodyTrivialZero))))
            "zero file cannot impersonate an empty source"))
        (match (body.body-fill!
          (&mut attempt)
          (buf.as-mut-bytes (&mut output))
          (body.body-cancellation false))
          [(HttpBodyFillEnd)
            (test.assert-true empty? "unexpected EOF")
            (match (body.body-finish!
              (&mut attempt)
              (& (policy.trailer-policy-empty))
              (body.body-cancellation false))
              [(HttpBodyFinished _ (HttpBodyClosed)) unit]
              [_ (io.panic "zero finish")])]
          [(HttpBodyFillErr (HttpBodyOverproduced) (HttpBodyClosed))
            (test.assert-true (not empty?) "extra byte")]
          [_ (io.panic "zero probe")])
        (let
          [counts (body.source-counts (& attempt))]
          (test.assert-i64-eq counts.produced 0 "probe not committed")
          (test.assert-i64-eq counts.fills 1 "one probe")
          (test.assert-i64-eq counts.closes 1 "one close")
          (test.assert-i64-eq
            (cast (buf.ref (& output) 0) : i64)
            0
            "probe wiped")
          (test.assert-i64-eq
            (cast (buf.ref (& output) 1) : i64)
            105
            "tail untouched"))
        (body.cleanup-body-source attempt)])))

(cfg
  windows
  (unsafe
    (extern (current-process) : i64 (:symbol "GetCurrentProcess"))))

(cfg
  windows
  (unsafe
    (extern (get-handle-count [process : i64] [count : (MutPtr i32)]) : i32 (:symbol "GetProcessHandleCount"))))

(define (open-count) : i64
  (cfg
    windows
    (unsafe
      (let
        [count : i32 0]
        (test.assert-true
          (!= (get-handle-count (current-process) (ptr-addr-of count)) 0)
          "count handles")
        (cast count : i64)))
    (match (fs.try-read-dir "/proc/self/fd")
      [(OkIoStringVector names) (fs.string-vector-len (& names))]
      [_ (io.panic "count descriptors")])))

(define (fill
  [attempt : (&mut (body.HttpBodySource input))]
  [output : (&mut buf.ByteBuf)]) : body.HttpBodyFill
  (body.body-fill!
    attempt
    (buf.as-mut-bytes output)
    (body.body-cancellation false)))

(define (finish [attempt : (&mut (body.HttpBodySource input))]) : unit
  (match (body.body-finish!
    attempt
    (& (policy.trailer-policy-empty))
    (body.body-cancellation false))
    [(HttpBodyFinished trailers (HttpBodyClosed))
      (test.assert-i64-eq
        (body.body-trailer-fields (& trailers)).len
        0
        "empty trailers")]
    [_ (io.panic "finish")]))

(define (invalid
  [path : (& str)]
  [plan : (& http.HttpRequestBodyPlan)]
  [limits : body.HttpBodySourceLimits]
  [upload : (& encode.HttpRequestBodyLimits)]) : unit
  (match (body.body-file path (descriptor plan limits) upload)
    [(HttpBodyFileReady attempt _)
      (body.cleanup-body-source attempt)
      (io.panic "invalid file accepted")]
    [(HttpBodyFileRejected (HttpBodyInvalidDescriptor)) unit]
    [_ (io.panic "descriptor must fail before open")]))

(define (preflight [missing : (& str)]) : unit
  (let
    [fixed (http.HttpRequestPlanFixed 5)]
    [limits (body.default-source-limits)]
    [upload (encode.default-request-body-limits)]
    (match (body.body-file missing (descriptor (& fixed) limits) (& upload))
      [(HttpBodyFileReady attempt _)
        (body.cleanup-body-source attempt)
        (io.panic "missing path accepted")]
      [(HttpBodyFileRejected (HttpBodyFileOpenError _)) unit]
      [_ (io.panic "open error")])
    (invalid missing (& (http.HttpRequestPlanNone)) limits (& upload))
    (invalid missing (& (http.HttpRequestPlanFixed -1)) limits (& upload))
    (invalid
      missing
      (& (http.HttpRequestPlanFixed 9223372036854775807))
      limits
      (& upload))
    (set! limits.max-fill-bytes 0)
    (invalid missing (& fixed) limits (& upload))
    (set! limits.max-fill-bytes 2)
    (set! limits.max-fill-calls 3)
    (invalid missing (& fixed) limits (& upload))
    (set! limits.max-fill-calls 4)
    (set! upload.max-input-bytes 1)
    (invalid missing (& fixed) limits (& upload))
    (set! upload.max-input-bytes 2)
    (set! upload.max-frame-bytes 0)
    (invalid missing (& fixed) limits (& upload))
    (set! upload.max-frame-bytes 65537)
    (invalid missing (& fixed) limits (& upload))))

(define (mismatch [path : (& str)] [length : i64] [change? : bool]) : unit
  (io.write-file path (buf.str-as-bytes "abc"))
  (let
    [plan (http.HttpRequestPlanFixed length)]
    [out (buf.from-string "....")]
    (with
      ([attempt
          (ready path (& plan) (body.default-source-limits))
          body.cleanup-body-source])
      (when change? (io.write-file path (buf.str-as-bytes "a")))
      (let
        [accepted : i64
          (if change?
            1
            (if (= length 2)
              2
              3))]
        (match (fill (&mut attempt) (&mut out))
          [(HttpBodyFillOk count)
            (test.assert-i64-eq count accepted "short read is progress")]
          [_ (io.panic "short read")])
        (match (fill (&mut attempt) (&mut out))
          [(HttpBodyFillErr (HttpBodyUnderproduced) (HttpBodyClosed))
            (test.assert-true (< accepted length) "short file")]
          [(HttpBodyFillErr (HttpBodyOverproduced) (HttpBodyClosed))
            (test.assert-i64-eq accepted length "extra byte")]
          [_ (io.panic "length mismatch")])
        (test.assert-i64-eq
          (body.source-counts (& attempt)).produced
          accepted
          "exact count")
        (match (body.poison-body-source! (&mut attempt))
          [(HttpBodyAlreadyClosed) unit]
          [_ (io.panic "duplicate close")])))))

(define (generate [path : (& str)] [blocks : i64]) : unit
  (match (io.file-open path (io.OpenWriteTruncate))
    [(ErrIoFile _) (io.panic "create fixture")]
    [(OkIoFile file)
      (let
        [block (buf.from-array (__tl_make-array u8 1024))]
        (for [i (iterator.range 0 1024)]
          (buf.bytes-set! (buf.as-mut-bytes (&mut block)) i (cast i : u8)))
        (for [_ (iterator.range 0 blocks)]
          (match (io.file-write (& file) (buf.as-bytes (& block)))
            [(OkIoUnit) unit]
            [(ErrIoUnit _) (io.panic "write block")]))
        (match (io.file-close file)
          [(OkIoUnit) unit]
          [(ErrIoUnit _) (io.panic "close fixture")]))]))

(define (stream [path : (& str)] [blocks : i64] [chunked? : bool]) : i64
  (generate path blocks)
  (let
    [size (* 1024 blocks)]
    [plan
      (if chunked?
        (http.HttpRequestPlanChunked
          (http.Http11ChunkedAuthorized)
          (http.header-name-set-empty))
        (http.HttpRequestPlanFixed size))]
    [limits (body.default-source-limits)]
    [out (buf.from-array (__tl_make-array u8 513))]
    (set! limits.max-fill-bytes 257)
    (set! limits.max-bytes size)
    (with
      ([attempt (ready path (& plan) limits) body.cleanup-body-source])
      (let
        [live (profile.alloc-live)]
        [offset : i64 0]
        (profile.alloc-reset-peak)
        (while (< offset size)
          (match (fill (&mut attempt) (&mut out))
            [(HttpBodyFillOk n)
              (test.assert-true (and (> n 0) (<= n 257)) "fill cap")
              (for [i (iterator.range 0 n)]
                (test.assert-true
                  (= (buf.ref (& out) i) (cast (+ offset i) : u8))
                  "stream content"))
              (+= offset n)]
            [_ (io.panic "stream stopped")]))
        (match (fill (&mut attempt) (&mut out))
          [(HttpBodyFillEnd) unit]
          [_ (io.panic "stream did not end")])
        (let
          [peak (- (profile.alloc-peak) live)]
          (test.assert-i64-eq
            (profile.alloc-live)
            live
            "temporary read storage reclaimed")
          (test.assert-true (<= peak 4096) "bounded peak")
          (finish (&mut attempt))
          (test.assert-i64-eq
            (body.source-counts (& attempt)).produced
            size
            "committed bytes")
          peak)))))

(define cancel-polls : i64
  0)

(define (poll) : bool
  (+= cancel-polls 1)
  (>= cancel-polls 2))

(define (cancel [path : (& str)] [before? : bool]) : unit
  (let
    [plan (http.HttpRequestPlanFixed 4)]
    [out (buf.from-string "....")]
    (set!
      cancel-polls
      (if before?
        1
        0))
    (with
      ([attempt
          (ready path (& plan) (body.default-source-limits))
          body.cleanup-body-source])
      (match (body.body-fill!
        (&mut attempt)
        (buf.as-mut-bytes (&mut out))
        (body.body-cancellation-live poll))
        [(HttpBodyFillErr (HttpBodyCanceled) (HttpBodyClosed)) unit]
        [_ (io.panic "cancellation")])
      (let
        [counts (body.source-counts (& attempt))]
        (test.assert-i64-eq counts.closes 1 "cancel closes")
        (test.assert-i64-eq counts.produced 0 "uncommitted")
        (test.assert-i64-eq
          counts.fills
          (if before?
            0
            1)
          "read boundary")
        (test.assert-i64-eq
          (cast (buf.ref (& out) 0) : i64)
          (if before?
            46
            0)
          "sensitive discard")))))

(define (leave-early [path : (& str)]) : i64
  (let
    [plan (http.HttpRequestPlanFixed 1)]
    (with
      ([_attempt
          (ready path (& plan) (body.default-source-limits))
          body.cleanup-body-source])
      (return 42))))

(define (cycles [path : (& str)]) : unit
  (let
    [plan (http.HttpRequestPlanFixed 1)]
    [out (buf.from-string ".")]
    (io.write-file path (buf.str-as-bytes "x"))
    (with
      ([input
          (match (io.file-open path (io.OpenRead))
            [(OkIoFile handle) (io.file-input handle)]
            [_ (io.panic "file input")])
          io.cleanup-file-input]
        [held
          (ready path (& plan) (body.default-source-limits))
          body.cleanup-body-source])
      (match (io.file-input-close! (&mut input))
        [(OkIoUnit) unit]
        [_ (io.panic "file input close")])
      (match (io.file-input-read (& input) 1)
        [(ErrIoRead (IoUnsupported _)) unit]
        [_ (io.panic "closed input readable")])
      (match (io.file-input-close! (&mut input))
        [(ErrIoUnit (IoUnsupported _)) unit]
        [_ (io.panic "input closed twice")])
      (for [i (iterator.range 0 1100)]
        (with-arena
          scratch
          (if (= (% i 2) 0)
            (test.assert-i64-eq (leave-early path) 42 "exit with owner")
            (match (body.body-close
              (ready path (& plan) (body.default-source-limits)))
              [(HttpBodyClosed) unit]
              [_ (io.panic "explicit close")]))))
      (match (fill (&mut held) (&mut out))
        [(HttpBodyFillOk 1)
          (test.assert-i64-eq (cast (buf.ref (& out) 0) : i64) 120 "held file")]
        [_ (io.panic "slot alias")])
      (match (fill (&mut held) (&mut out))
        [(HttpBodyFillEnd) (finish (&mut held))]
        [_ (io.panic "held probe")]))))

(define (faults [path : (& str)]) : unit
  (let
    [plan (http.HttpRequestPlanFixed 1)]
    [out (buf.from-string ".")]
    (io.write-file path (buf.str-as-bytes "x"))
    (for [stage (iterator.range 0 3)]
      (with
        ([attempt
            (ready path (& plan) (body.default-source-limits))
            body.cleanup-body-source])
        (when
          (> stage 0)
          (match (fill (&mut attempt) (&mut out))
            [(HttpBodyFillOk 1) unit]
            [_ (io.panic "read before failure")]))
        (when
          (= stage 2)
          (match (fill (&mut attempt) (&mut out))
            [(HttpBodyFillEnd) unit]
            [_ (io.panic "probe before failure")]))
        (file_driver.fail-handle)
        (if (= stage 2)
          (match (body.body-finish!
            (&mut attempt)
            (& (policy.trailer-policy-empty))
            (body.body-cancellation false))
            [(HttpBodyFinished _ (HttpBodyFileCloseError _)) unit]
            [_ (io.panic "close failure lost")])
          (match (fill (&mut attempt) (&mut out))
            [(HttpBodyFillErr
                (HttpBodyFileReadError _)
                (HttpBodyFileCloseError _))
              unit]
            [_ (io.panic "read and close error")]))
        (test.assert-i64-eq
          (body.source-counts (& attempt)).produced
          (if (= stage 0)
            0
            1)
          "read error progress")
        (test.assert-i64-eq
          (body.source-counts (& attempt)).closes
          1
          "failed close retired file")))))

(define (provide [_request : (& request (auth.ProviderRequest r c))]) : auth.ProviderResult
  (io.panic "unexpected credentials"))

(define (open-wire [_origin : (& r url.HttpOrigin)] [_target : (& r bytes)]) : wire.OpenResult
  (io.panic "unexpected open"))

(define (control [_interest : exchange.HttpExchangeInterest]) : exchange.HttpExchangeControl
  (exchange.HttpExchangeContinue))

(define (now-ms) : i64
  0)

(define (reject-before-open
  [path : (& str)]
  [bad-limits? : bool]
  [fail-close? : bool]) : unit
  (let
    [plan (http.HttpRequestPlanFixed 1)]
    [fields (http.headers-empty)]
    [generated
      (redirect.HttpRedirectProvenance
        (redirect.HttpRedirectGenerated)
        false
        false)]
    [sources (array generated generated)]
    [limits (auth.default-driver-limits)]
    [target
      (match (url.parse-http-url
        "http://unit.test/start"
        (url.default-url-limits))
        [(HttpUrlOk value) value]
        [_ (io.panic "invalid URL")])]
    (http.headers-push!
      (&mut fields)
      (redirect.redirect-generated-field "Host" "unit.test"))
    (http.headers-push!
      (&mut fields)
      (redirect.redirect-generated-field "Expect" "100-continue"))
    (when bad-limits? (set! limits.operations 0))
    (let
      [request
        (match (redirect.redirect-request
          target
          (http.HttpMethod (buf.from-string "POST"))
          (http.HttpRequestPlanFixed 1)
          fields
          (slice-view (& sources) 0 2))
          [(HttpRedirectRequestOk value) value]
          [_ (io.panic "invalid request")])]
      [attempt (ready path (& plan) (body.default-source-limits))]
      (when fail-close? (file_driver.fail-handle))
      (match (chain.start-owned
        request
        (chain.ChainOneShot attempt)
        (redirect.default-redirect-policy)
        limits
        (encode.default-request-body-limits)
        (policy.trailer-policy-empty)
        (chain.ChainDeadline 10 now-ms)
        (auth.AuthCallbacks provide open-wire control))
        [(ChainStopped progress reason)
          (test.assert-true
            (match reason
              [(ChainDriverStopped (InvalidLimits)) bad-limits?]
              [(ChainPreparationFailed (HttpExchangeUnsupportedExpect))
                (not bad-limits?)]
              [_ false])
            "primary rejection preserved")
          (match progress.last-source
            [(SourceReport report)
              (test.assert-i64-eq report.counts.fills 0 "rejected before read")
              (test.assert-i64-eq report.counts.produced 0 "nothing produced")
              (test.assert-i64-eq report.counts.finalizes 0 "no finalize")
              (test.assert-i64-eq
                report.counts.closes
                1
                "one close before admission")
              (test.assert-true
                (match report.close
                  [(HttpBodyClosed) (not fail-close?)]
                  [(HttpBodyFileCloseError _) fail-close?]
                  [_ false])
                "independent close status")]
            [_ (io.panic "missing retirement report")])]
        [_ (io.panic "admitted invalid request")]))))

(define factory-path : String
  "")

(define (factory-create
  [_context : i64]
  [descriptor : (body.HttpBodyDescriptor input)]) : (body.HttpBodySourceNew
    input)
  (match (body.body-file
    (& factory-path)
    descriptor
    (& (encode.default-request-body-limits)))
    [(HttpBodyFileReady attempt _) (body.HttpBodySourceReady attempt)]
    [(HttpBodyFileRejected error)
      (body.HttpBodySourceRejected error (body.HttpBodyAlreadyClosed))]))

(define factory-plan : http.HttpRequestBodyPlan
  (http.HttpRequestPlanFixed 1))

(define (factory-close [_context : i64]) : u16
  (cast 0 : u16))

(define (reject-factory [path : (& str)]) : unit
  (set! factory-path (string.copy path))
  (let
    [desc
      (body.body-descriptor
        (& factory-plan)
        (body.default-source-limits)
        (http.HttpHeaderSensitive))]
    (match (unsafe
      (body.body-custom-factory desc 0 factory-create factory-close 1))
      [(HttpBodyFactoryReady factory (HttpBodyReplay replay))
        (match (body.body-factory-create
          factory
          (body.body-replay-token replay)
          (body.body-cancellation false))
          [(HttpBodyCreateFailed
              kept
              (HttpBodyFactorySourceMismatch (HttpBodyClosed) (HttpBodyClosed)))
            (body.cleanup-body-factory kept)]
          [(HttpBodyCreateFailed kept _)
            (body.cleanup-body-factory kept)
            (io.panic "file rejected for wrong reason")]
          [(HttpBodyCreated kept attempt)
            (body.cleanup-body-factory kept)
            (body.cleanup-body-source attempt)
            (io.panic "file replayed")])]
      [(HttpBodyFactoryReady kept _)
        (body.cleanup-body-factory kept)
        (io.panic "no replay token")]
      [(HttpBodyFactoryRejected _ _) (io.panic "factory rejected")])))

(define (main) : i64
  (match (fs.try-create-temp-dir "typelisp-http-file")
    [(ErrIoString _) 1]
    [(OkIoString directory)
      (let
        [path (fs.path-join (& directory) "data")]
        [baseline (open-count)]
        (preflight (& path))
        (io.write-file (& path) (buf.str-as-bytes ""))
        (zero (& path) true)
        (io.write-file (& path) (buf.str-as-bytes "x"))
        (zero (& path) false)
        (mismatch (& path) 2 false)
        (mismatch (& path) 4 false)
        (mismatch (& path) 3 true)
        (faults (& path))
        (for [fail-close? (array false true)]
          (reject-before-open (& path) true fail-close?)
          (reject-before-open (& path) false fail-close?))
        (reject-factory (& path))
        (cycles (& path))
        (cancel (& path) true)
        (cancel (& path) false)
        (let
          [small (stream (& path) 4 false)]
          [large (stream (& path) 1024 false)]
          [unknown (stream (& path) 1024 true)]
          (test.assert-i64-eq large small "fixed peak")
          (test.assert-i64-eq unknown small "chunked peak"))
        (test.assert-i64-eq (open-count) baseline "no leaked file")
        (test.assert-i64-eq (fs.remove-file-status (& path)) 0 "remove data")
        (test.assert-i64-eq
          (fs.remove-dir-status (& directory))
          0
          "remove directory")
        42)]))