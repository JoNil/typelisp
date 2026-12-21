;; Coordinator tests across transports: the same upload-pack transcripts are
;; served as one pkt-line stream and as smart-HTTP/1.1 responses on scripted
;; connections. Every pin kind in both object formats must stage the same
;; verified commit, commit object and checkout inventory with the same events
;; and counters, and every failure must stop in its own phase with a closed
;; reason before any later phase starts.
(import git_acquire_core as acquire)
(import git_acquire_http_core as http)
(import git_acquire_ssh_core as ssh_session)
(import git_acquire_tests as suite)
(import git_checkout_inventory_core as inv)
(import git_checkout_materialize_core as materialize)
(import git_checkout_materialize_tests as fixture)
(import git_checkout_plan_core as plan)
(import git_http_transport_core as gh)
(import git_object_core as git)
(import git_protocol_tests as wire_fixture)
(import git_ssh_transport_core as gs)
(import stdlib.byte_buf)
(import stdlib.fs)
(import stdlib.fs_rooted as rooted)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.net.http_body_decode as body)
(import stdlib.net.http_exchange as exchange)
(import stdlib.net.url)
(import stdlib.str_cat)
(import stdlib.string)

;; --- scripted smart HTTP -----------------------------------------------------
;; Connection k answers request k with `responses[k - 1]` once the request
;; arrived and then closes, so each request needs a fresh connection.
(define responses : (Array String 3)
  (make-array String 3))
(define http-transcript : (Array String 3)
  (make-array String 3))
(define progress-transcript : (Array String 3)
  (make-array String 3))
(define progress-outbound : (Array String 2)
  (make-array String 2))
(define progress-round : i64
  0)
(define progress-offset : i64
  0)
(define progress-rounds : i64
  2)
(define progress-mode : bool
  false)

;; Request bytes, recorded without allocating from inside the exchange.
(define sent : (Array u8 16384)
  (make-array u8 16384))
(define sent-size : i64
  0)
(define request-start : (Array i64 3)
  (make-array i64 3))
(define request-size : (Array i64 3)
  (make-array i64 3))
(define served : i64
  0)
(define connects : i64
  0)
(define closes : i64
  0)
(define waits : i64
  0)
(define status-line : String
  "200 OK")
(define extra-header : String
  "")
(define chunked-response : bool
  false)
(define last-wire : i64
  -1)
(define max-wire : i64
  0)
(define refuse : bool
  false)
(define link-limits : gh.GitHttpLimits
  (gh.git-http-default-limits))

(define (http-hex [value : i64]) : String
  (let
    [digits : String "0123456789abcdef"]
    [out : String ""]
    (while true
      (set!
        out
        (str_cat.str-cat (string.substring (& digits) (% value 16) 1) out))
      (set! value (/ value 16))
      (when (= value 0) (return out)))
    out))

(define (http-chunked-body [payload : (& str)]) : String
  (let
    [out : String ""]
    [count : i64 (string.string-length payload)]
    [at : i64 0]
    (while (< at count)
      (let
        [take : i64
          (if (< (- count at) 97)
            (- count at)
            97)]
        (set!
          out
          (str_cat.str-cat
            out
            (http-hex take)
            "\r\n"
            (string.substring payload at take)
            "\r\n"))
        (set! at (+ at take))))
    (str_cat.str-cat out "0\r\n\r\n")))

(define (http-chunked-length [payload : (& str)]) : i64
  (let
    [body : String (http-chunked-body payload)]
    (string.string-length (& body))))

(define (response [kind : (& str)] [payload : (& str)]) : String
  (str_cat.str-cat
    "HTTP/1.1 "
    (string.copy (& status-line))
    "\r\nContent-Type: application/x-git-upload-pack-"
    (string.copy kind)
    "\r\n"
    (string.copy (& extra-header))
    "Connection: close\r\n"
    (if chunked-response
      (str_cat.str-cat
        "Transfer-Encoding: chunked\r\n\r\n"
        (http-chunked-body payload))
      (str_cat.str-cat
        "Content-Length: "
        (string.int->string (string.string-length payload))
        "\r\n\r\n"
        (string.copy payload)))))

;; Answer with the transcripts `suite.v2` scripted last.
(define (respond!) : unit
  (set!
    (array-ref responses 0)
    (response "advertisement" (& (array-ref http-transcript 0))))
  (set!
    (array-ref responses 1)
    (response "result" (& (array-ref http-transcript 1))))
  (set!
    (array-ref responses 2)
    (response "result" (& (array-ref http-transcript 2)))))

;; Serve the transcripts `suite.v2` scripted last with 200 responses.
(define (serve!) : unit
  (set! status-line "200 OK")
  (set! extra-header "")
  (set! chunked-response false)
  (set! link-limits (gh.git-http-default-limits))
  (set! last-wire -1)
  (set! max-wire 0)
  (set! progress-mode false)
  (for [i (iterator.range 0 3)]
    (set!
      (array-ref http-transcript i)
      (string.copy (& (array-ref suite.transcript i)))))
  (respond!)
  (set! sent-size 0)
  (for [i (iterator.range 0 3)]
    (set! (array-ref request-start i) 0)
    (set! (array-ref request-size i) 0))
  (set! served 0)
  (set! connects 0)
  (set! closes 0)
  (set! waits 0)
  (set! refuse false))

;; Copy at most 61 unserved bytes of `input`.
(define (fill! [input : (& str)] [output : (&mut bytes)]) : i64
  (let
    [count : i64 (- (string.string-length input) served)]
    (when (> count 61) (set! count 61))
    (when
      (> count (byte_buf.bytes-mut-length output))
      (set! count (byte_buf.bytes-mut-length output)))
    (for [index (iterator.range 0 count)]
      (byte_buf.bytes-set!
        output
        index
        (cast (string.string-ref input (+ served index)) : u8)))
    count))

(define (http-read [context : i64] [output : (&mut bytes)]) : exchange.HttpExchangeIo
  (fixture.require (= context connects) "read on a stale connection")
  ;; Answer once the whole request arrived: the discovery head, or the
  ;; session's exact pkt-line body after the POST head.
  (unless
    (ends-with?
      (& (request-text (- context 1)))
      (&
        (if (= context 1)
          "\r\n\r\n"
          (string.copy (& (array-ref suite.outbound (- context 2)))))))
    (return (exchange.HttpExchangeWouldBlock)))
  (let
    [count : i64 (fill! (& (array-ref responses (- context 1))) output)]
    (+= served count)
    (if (= count 0)
      (exchange.HttpExchangeTerminal (body.HttpBodyOrderlyEof))
      (exchange.HttpExchangeProgress count))))

(define (http-write [context : i64] [input : (& bytes)]) : exchange.HttpExchangeIo
  (fixture.require (= context connects) "write on a stale connection")
  (let
    [count (byte_buf.bytes-length input)]
    (fixture.require (<= (+ sent-size count) 16384) "request bytes fit")
    (when
      (= (array-ref request-size (- context 1)) 0)
      (set! (array-ref request-start (- context 1)) sent-size))
    (for [i (iterator.range 0 count)]
      (set! (array-ref sent (+ sent-size i)) (byte_buf.bytes-get input i 0)))
    (+= sent-size count)
    (set!
      (array-ref request-size (- context 1))
      (+ (array-ref request-size (- context 1)) count))
    (exchange.HttpExchangeProgress count)))

;; Request `index` as text.
(define (request-text [index : i64]) : String
  (let
    [start (array-ref request-start index)]
    [size (array-ref request-size index)]
    [buffer (byte_buf.from-array (__tl_make-array u8 size))]
    (let
      [view (byte_buf.as-mut-bytes (&mut buffer))]
      (for [i (iterator.range 0 size)]
        (byte_buf.bytes-set! view i (array-ref sent (+ start i)))))
    (byte_buf.bytes-to-string (byte_buf.as-bytes (& buffer)))))

(define (http-close [_context : i64]) : unit
  (+= closes 1))

(define (http-connect) : http.Connection
  (if (or refuse (>= connects 3))
    (http.Unavailable)
    (begin
      (+= connects 1)
      (set! served 0)
      (http.Open
        (exchange.exchange-open
          (exchange.exchange-adapter
            connects
            http-read
            http-write
            http-close
            (body.HttpBodyPlainTransport)))))))

(define (http-wait [_interest : exchange.HttpExchangeInterest] [wire : i64]) : exchange.HttpExchangeControl
  (fixture.require (>= wire last-wire) "HTTP wire progress is monotonic")
  (set! last-wire wire)
  (when (> wire max-wire) (set! max-wire wire))
  (+= waits 1)
  (if (< waits 100000)
    (exchange.HttpExchangeContinue)
    (exchange.HttpExchangeCancel)))

(define (keep-going) : bool
  true)

(define (progress-read-from [wire : (& str)] [max-bytes : i64]) : acquire.Input
  (let
    [remaining (- (string.string-length wire) progress-offset)]
    (cond
      [(= remaining 0)
        (if (= progress-round progress-rounds)
          (End)
          (ReadFailed))]
      [else
        (let
          [size
            (if (< remaining 7)
              remaining
              (if (< max-bytes 7)
                max-bytes
                7))]
          [chunk (string.substring wire progress-offset size)]
          (+= progress-offset size)
          (Chunk chunk))])))

(define (progress-read [max-bytes : i64]) : acquire.Input
  (progress-read-from
    (& (array-ref progress-transcript progress-round))
    max-bytes))

(define (progress-write [request : (& str)]) : bool
  (fixture.require
    (< progress-round progress-rounds)
    "unexpected progress request")
  (fixture.require
    (=
      progress-offset
      (string.string-length (& (array-ref progress-transcript progress-round))))
    "progress request preceded response boundary")
  (fixture.require
    (string.eq request (& (array-ref progress-outbound progress-round)))
    "unexpected progress request bytes")
  (+= progress-round 1)
  (set! progress-offset 0)
  true)

(define progress-script : acquire.Wire
  (acquire.Wire progress-read progress-write keep-going))

(define (link) : http.Link
  (http.Link
    (match (url.parse-http-url
      "http://example.test/repo.git"
      (url.default-url-limits))
      [(HttpUrlOk value) value]
      [(HttpUrlErr _) (io.panic "fixture URL")])
    link-limits
    http-connect
    http-wait
    keep-going))

(define (use-chunked!) : unit
  (set! chunked-response true)
  (respond!))

;; --- runs --------------------------------------------------------------------
(defenum Transport
  (Pkt)
  (Http))

(define (request [pin : (& git.GitRevSelector)]) : acquire.Request
  (acquire.Request (suite.copy-pin pin) (acquire.Any) (acquire.default-limits)))

(define (request-with [pin : (& git.GitRevSelector)] [limits : acquire.Limits]) : acquire.Request
  (acquire.Request (suite.copy-pin pin) (acquire.Any) limits))

(define (fetched-request
  [transport : (& Transport)]
  [request : acquire.Request]
  [report : (&mut acquire.Report)]) : acquire.ResultVerified
  (suite.clear-events)
  (match transport
    [(Pkt)
      (if progress-mode
        (acquire.acquire request (& progress-script) report suite.record)
        (acquire.acquire request (& suite.script) report suite.record))]
    [(Http) (http.fetch (link) request report suite.record)]))

(define (fetched
  [transport : (& Transport)]
  [pin : (& git.GitRevSelector)]
  [report : (&mut acquire.Report)]) : acquire.ResultVerified
  (fetched-request transport (request pin) report))

(define (result-with
  [transport : (& Transport)]
  [pin : (& git.GitRevSelector)]
  [limits : acquire.Limits]) : acquire.ResultVerified
  (let
    [report (acquire.new-report)]
    (fetched-request transport (request-with pin limits) (&mut report))))

;; Run one acquisition into a fresh stage under `path`.
(define (stage-run-with
  [transport : (& Transport)]
  [pin : (& git.GitRevSelector)]
  [fetch-limits : acquire.Limits]
  [limits : plan.Limits]
  [cancel : (-> materialize.Poll bool)]
  [path : (& str)]) : acquire.ResultAcquired
  (with
    ([root (rooted.open-root path rooted.never-cancelled) rooted.drop-directory])
    (with
      ([stage
          (rooted.create-directory (& root) "stage" rooted.never-cancelled)
          rooted.drop-directory]
        [pins (materialize.new-identities) materialize.drop-identities])
      (fixture.require
        (rooted.ok? (rooted.directory-status (& stage)).operation)
        "create stage")
      (let
        [report (acquire.new-report)]
        [source
          (fetched-request
            transport
            (request-with pin fetch-limits)
            (&mut report))]
        [result
          (acquire.fetch-checkout!
            source
            report
            limits
            (materialize.Options false)
            (materialize.Target (& stage) (&mut pins))
            cancel
            suite.record)]
        (fixture.require
          (rooted.ok? (rooted.close-directory! (&mut stage)))
          "close stage")
        (fixture.require
          (rooted.ok? (rooted.close-directory! (&mut root)))
          "close stage parent")
        result))))

(define (stage-run
  [transport : (& Transport)]
  [pin : (& git.GitRevSelector)]
  [limits : plan.Limits]
  [cancel : (-> materialize.Poll bool)]
  [path : (& str)]) : acquire.ResultAcquired
  (stage-run-with transport pin (acquire.default-limits) limits cancel path))

(define (never [_at : materialize.Poll]) : bool
  false)

(define (always [_at : materialize.Poll]) : bool
  true)

(define (encoded [acquired : (& acquire.Acquired)]) : String
  (match (inv.git-inventory-encode (& acquired.inventory))
    [(Ok bytes) bytes]
    [(Err _) (io.panic "staged inventory does not encode")]))

(define (phase-code [phase : (& acquire.Phase)]) : i64
  (match phase
    [(Resolving) 0]
    [(Negotiating) 1]
    [(Fetching) 2]
    [(Verifying) 3]
    [(Planning) 4]
    [(Materializing) 5]
    [(Indexing) 6]
    [(Done) 7]))

;; Stage `pin` and return its commit, commit object and inventory, joined.
(define (staged
  [transport : (& Transport)]
  [pin : (& git.GitRevSelector)]
  [want : (& str)]) : String
  (let
    [path (fixture.temp "." "git-acquire-session")]
    [stage (fixture.child (& path) "stage")]
    [acquired
      (match (stage-run transport pin (plan.v1-limits) never (& path))
        [(Ok acquired) acquired]
        [(Err _) (io.panic "staged acquisition failed")])]
    (suite.require-events 123456 6 "acquisition and checkout events")
    (fixture.require
      (match acquired.report.negotiation
        [(Agreed facts) (= facts.deepen suite.negotiated-deepen)]
        [(Pending) false])
      "negotiation missing from report")
    (fixture.require (= (phase-code (& acquired.report.phase)) 7) "done phase")
    (fixture.require
      (string.eq (& acquired.commit.hex) want)
      "staged the selected commit")
    (fixture.require
      (and
        (> acquired.report.refs 0)
        (> acquired.report.pack-bytes 0)
        (> acquired.report.objects 0)
        (> acquired.report.entries 0)
        (> acquired.report.inventory-bytes 0))
      "acquisition counters")
    (fixture.check-file
      (& (fixture.child (& stage) "typelisp.pkg"))
      "(package \"fixture\")\n"
      false)
    (fixture.check-absent (& (fixture.child (& stage) "unselected")))
    (suite.remove-tree (& stage))
    (fixture.require-io (fs.try-remove-dir (& path)))
    (str_cat.str-cat
      (string.copy (& acquired.commit.hex))
      " "
      (string.int->string acquired.report.pack-bytes)
      " "
      (string.int->string acquired.report.objects)
      " "
      (string.copy (& acquired.raw))
      " "
      (encoded (& acquired)))))

(define (ends-with? [text : (& str)] [suffix : (& str)]) : bool
  (let
    [size (string.string-length text)]
    [tail (string.string-length suffix)]
    (and
      (>= size tail)
      (string.eq (& (string.substring text (- size tail) tail)) suffix))))

;; --- scenarios ---------------------------------------------------------------
;; 0: depth-one branch, 1: nested annotated tag, 2: advertised exact commit.
(define (pin-for [wide : bool] [kind : i64]) : git.GitRevSelector
  (cond
    [(= kind 0) (git.Branch "refs/heads/main")]
    [(= kind 1) (git.GitRevSelector.Tag "refs/tags/outer")]
    [else (git.ExactId (suite.commit-id wide))]))

(define (script-progress! [wide : bool] [kind : i64] [body : (& str)]) : unit
  (script! wide kind body)
  (for [i (iterator.range 0 3)]
    (set!
      (array-ref progress-transcript i)
      (string.copy (& (array-ref suite.transcript i)))))
  (for [i (iterator.range 0 2)]
    (set!
      (array-ref progress-outbound i)
      (string.copy (& (array-ref suite.outbound i)))))
  (let
    [final : String (string.copy (& (array-ref progress-transcript 2)))]
    (set!
      (array-ref progress-transcript 2)
      (str_cat.str-cat
        (string.substring (& final) 0 (- (string.string-length (& final)) 4))
        (wire_fixture.gp-band 2 "Enumerating objects: 3, done.\n")
        "0000")))
  (for [i (iterator.range 0 3)]
    (set!
      (array-ref http-transcript i)
      (string.copy (& (array-ref progress-transcript i)))))
  (set! progress-round 0)
  (set! progress-offset 0)
  (set! progress-rounds 2)
  (set! progress-mode true)
  (respond!))

(define (transcript-total) : i64
  (+
    (+
      (string.string-length (& (array-ref http-transcript 0)))
      (string.string-length (& (array-ref http-transcript 1))))
    (string.string-length (& (array-ref http-transcript 2)))))

(define (chunked-total) : i64
  (+
    (+
      (http-chunked-length (& (array-ref http-transcript 0)))
      (http-chunked-length (& (array-ref http-transcript 1))))
    (http-chunked-length (& (array-ref http-transcript 2)))))

(define (script! [wide : bool] [kind : i64] [body : (& str)]) : unit
  (let
    [id (suite.commit-id wide)]
    (cond
      [(= kind 0)
        (suite.v2
          wide
          (& id)
          "refs/heads/main"
          (suite.ref-line (string.copy (& id)) "refs/heads/main")
          (& id)
          body)]
      [(= kind 1)
        (let
          [tag (suite.tag-id wide)]
          (suite.v2
            wide
            ""
            "refs/tags/outer"
            (wire_fixture.gp-line
              (str_cat.str-cat
                (string.copy (& tag))
                " refs/tags/outer peeled:"
                (string.copy (& id))))
            (& tag)
            body))]
      [else
        (suite.v2
          wide
          ""
          ""
          (suite.ref-line (string.copy (& id)) "HEAD")
          (& id)
          body)])
    (serve!)))

;; Both transports stage the same verified result from the same transcripts.
(define (agree [wide : bool] [kind : i64]) : unit
  (let
    [pin (pin-for wide kind)]
    [want (suite.commit-id wide)]
    [body (suite.full-pack wide)]
    (script! wide kind (& body))
    (let
      [over-pkt (staged (& (Pkt)) (& pin) (& want))]
      (script! wide kind (& body))
      (let
        [over-http (staged (& (Http)) (& pin) (& want))]
        (fixture.require
          (string.eq (& over-pkt) (& over-http))
          "pkt and HTTP sessions staged different results")
        (fixture.require
          (and (= connects 3) (= closes 3))
          "one closed connection per HTTP exchange")
        ;; Each POST carried exactly the session's request.
        (fixture.require
          (and
            (ends-with? (& (request-text 1)) (& (array-ref suite.outbound 0)))
            (ends-with? (& (request-text 2)) (& (array-ref suite.outbound 1))))
          "HTTP requests")))))

;; Stage over any transport and require a failure that left the stage empty.
(define (fails-on
  [transport : (& Transport)]
  [pin : (& git.GitRevSelector)]
  [fetch-limits : acquire.Limits]
  [limits : plan.Limits]
  [cancel : (-> materialize.Poll bool)]) : acquire.Failure
  (let
    [path (fixture.temp "." "git-acquire-session-fail")]
    [stage (fixture.child (& path) "stage")]
    (match (stage-run-with transport pin fetch-limits limits cancel (& path))
      [(Ok _)
        (io.panic
          (str_cat.str-cat
            "failing acquisition staged a checkout: "
            (string.copy (& status-line))
            (if refuse
              " refused"
              "")))]
      [(Err failure)
        (fixture.check-absent (& (fixture.child (& stage) "typelisp.pkg")))
        (fixture.require-io (fs.try-remove-dir (& stage)))
        (fixture.require-io (fs.try-remove-dir (& path)))
        failure])))

(define (fails
  [pin : (& git.GitRevSelector)]
  [limits : plan.Limits]
  [cancel : (-> materialize.Poll bool)]) : acquire.Failure
  (fails-on (& (Http)) pin (acquire.default-limits) limits cancel))

(define (stopped-in
  [failure : (& acquire.Failure)]
  [phase : i64]
  [message : String]) : unit
  (fixture.require (= (phase-code (& failure.report.phase)) phase) message))

;; The fixture has one root and one file. The first two successful lookups
;; are in planning, and the third reads the blob again for the writer.
(define (lookup-failures) : unit
  (let
    [branch (pin-for false 0)]
    [body (suite.full-pack false)]
    ;; Keep the two tags and two commits, omitting both trees and blobs.
    [incomplete
      (str_cat.str-cat
        "5041434b0000000200000004"
        (string.substring (& body) 24 950)
        "0a4a41fc49a948e01bbcd24775f15c550acbf75e")]
    (script! false 0 (& incomplete))
    (match (fails (& branch) (plan.v1-limits) never).error
      [(Plan error)
        (match error.class
          [(MissingObject) unit]
          [_ (io.panic "wrong missing root error")])]
      [_ (io.panic "missing root lost its plan error")])
    (for [stop (iterator.range 1 4)]
      (script! false 0 (& body))
      (let
        ;; Only the synchronous poll below mutates this counter.
        [advances : i64 0]
        [counter
          (unsafe
            (ptr-addr-of advances))]
        [failure
          (fails
            (& branch)
            (plan.v1-limits)
            (lambda ([at : materialize.Poll]) : bool
              (when (= at (Polled)) (return false))
              (unsafe
                (ptr-write! counter (+ (ptr-read counter) 1))
                (= (ptr-read counter) stop))))]
        (match failure.error
          [(Cancelled) unit]
          [_ (io.panic "one-shot lookup cancellation lost")])
        (stopped-in
          (& failure)
          (if (< stop 3)
            4
            5)
          "lookup cancellation phase")
        (fixture.require (= advances stop) "continued after cancellation")
        ;; The writer's lookup follows the reported plan.
        (if (< stop 3)
          (suite.require-events 1234 4 "events before lookup cancellation")
          (suite.require-events 12345 5 "events before writer cancellation"))))))

(define (failures) : unit
  (let
    [branch (pin-for false 0)]
    [body (suite.full-pack false)]
    ;; Resolution failures open no fetch and emit no event.
    (suite.v2
      false
      ""
      "refs/heads/other"
      (suite.ref-line (suite.commit-id false) "refs/heads/main")
      ""
      (& body))
    (serve!)
    (let
      [failure
        (fails (& (git.Branch "refs/heads/other")) (plan.v1-limits) never)]
      (match failure.error
        [(Unadvertised) unit]
        [_ (io.panic "unadvertised branch error")])
      (stopped-in (& failure) 0 "unadvertised branch phase")
      (fixture.require
        (= failure.report.refs 1)
        "lost the rejected listing count")
      (suite.require-events 0 0 "events of an unadvertised branch")
      (fixture.require (= connects 2) "unadvertised branch fetched"))
    (script! false 0 (& body))
    (set! refuse true)
    (let
      [failure (fails (& branch) (plan.v1-limits) never)]
      (match failure.error
        [(Transport (Refused)) unit]
        [_ (io.panic "refused connection error")])
      (stopped-in (& failure) 0 "refused connection phase")
      (suite.require-events 0 0 "events after refused connection"))
    (script! false 0 (& body))
    (set! status-line "404 Not Found")
    (respond!)
    (let
      [failure (fails (& branch) (plan.v1-limits) never)]
      (match failure.error
        [(Transport (HttpStatus)) unit]
        [_ (io.panic "HTTP status error")])
      (stopped-in (& failure) 0 "HTTP status phase"))
    (script! false 0 (& body))
    (set! status-line "302 Found")
    (set! extra-header "Location: http://example.test/elsewhere.git\r\n")
    (respond!)
    (match (fails (& branch) (plan.v1-limits) never).error
      [(Transport (Redirect)) unit]
      [_ (io.panic "HTTP redirect error")])
    ;; A corrupt pack stops before verification ends and before planning.
    (let
      [corrupt
        (str_cat.str-cat
          (string.substring (& body) 0 200)
          (if (= (string.string-ref (& body) 200) '0')
            "1"
            "0")
          (string.substring
            (& body)
            201
            (- (string.string-length (& body)) 201)))]
      (script! false 0 (& corrupt))
      (let
        [failure (fails (& branch) (plan.v1-limits) never)]
        (match failure.error
          [(Pack _) unit]
          [_ (io.panic "corrupt pack error")])
        (fixture.require
          (let
            [phase (phase-code (& failure.report.phase))]
            (or (= phase 2) (= phase 3)))
          "corrupt pack phase")
        (fixture.require (<= suite.event-count 3) "events after a corrupt pack")))
    ;; Checkout limits and cancellation stop after verification, with no
    ;; checkout event and an empty stage.
    (script! false 0 (& body))
    (let
      [limits (plan.v1-limits)]
      (set! limits.entries 0)
      (let
        [failure (fails (& branch) limits never)]
        (match failure.error
          [(Plan _) unit]
          [_ (io.panic "checkout plan limit error")])
        (stopped-in (& failure) 4 "checkout plan limit phase")
        (suite.require-events 1234 4 "events before a plan failure")))
    (script! false 0 (& body))
    (let
      [failure (fails (& branch) (plan.v1-limits) always)]
      (match failure.error
        [(Cancelled) unit]
        [_ (io.panic "cancelled checkout error")])
      (stopped-in (& failure) 4 "cancelled checkout phase")
      (suite.require-events 1234 4 "events before cancellation"))))

(define (wire-limits [wire : i64]) : acquire.Limits
  (let
    [limits (acquire.default-limits)]
    (set! limits.max-wire-bytes wire)
    limits))

(define (expect-wire-success
  [transport : (& Transport)]
  [pin : (& git.GitRevSelector)]
  [limits : acquire.Limits]
  [message : String]) : unit
  (match (result-with transport pin limits)
    [(Ok _) unit]
    [(Err _) (io.panic (string.copy (& message)))])
  (suite.require-events 1234 4 message))

(define (expect-wire-failure
  [transport : (& Transport)]
  [pin : (& git.GitRevSelector)]
  [limits : acquire.Limits]
  [phase : i64]
  [events : i64]
  [count : i64]
  [message : String]) : unit
  (let
    [failure (fails-on transport pin limits (plan.v1-limits) never)]
    (match failure.error
      [(WireLimit) unit]
      [_ (io.panic (string.copy (& message)))])
    (stopped-in (& failure) phase (string.copy (& message)))
    (suite.require-events events count message)))

;; Exact and one-byte-over cumulative response-body wire budgets govern both
;; transports, including progress traffic, chunk framing and reconnects.
(define (cumulative-wire-limits) : unit
  (let
    [pin (pin-for false 0)]
    [body (suite.full-pack false)]
    (script-progress! false 0 (& body))
    (let
      [wire : i64 (transcript-total)]
      [chunked : i64 (chunked-total)]
      (expect-wire-success
        (& (Pkt))
        (& pin)
        (wire-limits wire)
        "packet exact cumulative wire limit")
      (script-progress! false 0 (& body))
      (expect-wire-failure
        (& (Pkt))
        (& pin)
        (wire-limits (- wire 1))
        2
        12
        2
        "packet one-byte-over cumulative wire limit")
      (script-progress! false 0 (& body))
      (expect-wire-success
        (& (Http))
        (& pin)
        (wire-limits wire)
        "HTTP fixed exact cumulative wire limit")
      (fixture.require
        (and (= connects 3) (= closes 3) (> max-wire 0))
        "HTTP fixed exact closes and counts wire progress")
      (script-progress! false 0 (& body))
      (expect-wire-failure
        (& (Http))
        (& pin)
        (wire-limits (- wire 1))
        2
        12
        2
        "HTTP fixed one-byte-over cumulative wire limit")
      (fixture.require
        (and (= connects 3) (= closes 3))
        "HTTP fixed limit closes every connection once")
      (script-progress! false 0 (& body))
      (use-chunked!)
      (expect-wire-success
        (& (Http))
        (& pin)
        (wire-limits chunked)
        "HTTP chunked exact cumulative wire limit")
      (fixture.require
        (and (= connects 3) (= closes 3) (> max-wire chunked))
        "HTTP chunked exact closes and counts body wire progress")
      (script-progress! false 0 (& body))
      (use-chunked!)
      (expect-wire-failure
        (& (Http))
        (& pin)
        (wire-limits (- chunked 1))
        2
        12
        2
        "HTTP chunked one-byte-over cumulative wire limit including final framing")
      (fixture.require
        (and (= connects 3) (= closes 3))
        "HTTP chunked limit closes every connection once"))))

;; Tighter link and request bounds still win over the other side of the
;; intersection.
(define (tighter-caps) : unit
  (let
    [pin (pin-for false 0)]
    [body (suite.full-pack false)]
    (script! false 0 (& body))
    (set! link-limits (gh.git-http-default-limits))
    (set! link-limits.max-discovery-bytes 50)
    (let
      [failure
        (fails-on
          (& (Http))
          (& pin)
          (acquire.default-limits)
          (plan.v1-limits)
          never)]
      (match failure.error
        [(WireLimit) unit]
        [_ (io.panic "tighter discovery payload cap lost")])
      (stopped-in (& failure) 0 "tighter discovery payload phase")
      (fixture.require
        (and (= connects 1) (= closes 1))
        "tighter discovery cap closes once")
      (suite.require-events 0 0 "events after tighter discovery cap"))
    (script! false 0 (& body))
    (set! link-limits (gh.git-http-default-limits))
    (set! link-limits.max-response-bytes 200)
    (expect-wire-failure
      (& (Http))
      (& pin)
      (acquire.default-limits)
      2
      12
      2
      "tighter response payload cap lost")
    (fixture.require
      (and (= connects 3) (= closes 3))
      "tighter response cap closes every connection once")
    (script! false 0 (& body))
    (set! link-limits (gh.git-http-default-limits))
    (set! link-limits.max-request-bytes 10)
    (let
      [failure
        (fails-on
          (& (Http))
          (& pin)
          (acquire.default-limits)
          (plan.v1-limits)
          never)]
      (match failure.error
        [(RequestLimit) unit]
        [_ (io.panic "tighter link request cap lost")])
      (fixture.require
        (and (= connects 1) (= closes 1))
        "tighter link request cap closes once"))
    (script! false 0 (& body))
    (let
      [limits (acquire.default-limits)]
      (set! limits.max-request-bytes 10)
      (let
        [failure (fails-on (& (Http)) (& pin) limits (plan.v1-limits) never)]
        (match failure.error
          [(RequestLimit) unit]
          [_ (io.panic "tighter request cap lost on HTTP")])
        (fixture.require
          (and (= connects 1) (= closes 1))
          "tighter request cap closes once")))
    (script! false 0 (& body))
    (let
      [limits (acquire.default-limits)]
      (set! limits.max-request-bytes 10)
      (let
        [failure (fails-on (& (Pkt)) (& pin) limits (plan.v1-limits) never)]
        (match failure.error
          [(RequestLimit) unit]
          [_ (io.panic "tighter request cap lost on pkt")])))
    (script! false 0 (& body))
    (let
      [wire : i64 (transcript-total)]
      (set! link-limits (gh.git-http-default-limits))
      (set! link-limits.max-body-wire-bytes wire)
      (expect-wire-success
        (& (Http))
        (& pin)
        (acquire.default-limits)
        "tighter link cumulative wire cap exact")
      (script! false 0 (& body))
      (set! link-limits (gh.git-http-default-limits))
      (set! link-limits.max-body-wire-bytes (- wire 1))
      (expect-wire-failure
        (& (Http))
        (& pin)
        (acquire.default-limits)
        2
        12
        2
        "tighter link cumulative wire cap lost"))))

;; Checkout resource bounds remain enforced around the HTTP boundary.
(define (checkout-bounds) : unit
  (let
    [pin (pin-for false 0)]
    [body (suite.full-pack false)]
    (script! false 0 (& body))
    (let
      [limits (acquire.default-limits)]
      (set! limits.pack.max-pack-bytes 200)
      (match (fails-on (& (Http)) (& pin) limits (plan.v1-limits) never).error
        [(Pack _) unit]
        [_ (io.panic "pack byte bound lost")]))
    (script! false 0 (& body))
    (let
      [limits (acquire.default-limits)]
      (set! limits.pack.max-inflated-bytes 5)
      (match (fails-on (& (Http)) (& pin) limits (plan.v1-limits) never).error
        [(Pack (InflatedLimit)) unit]
        [_ (io.panic "pack inflated bound lost")]))
    (script! false 0 (& body))
    (let
      [limits (acquire.default-limits)]
      (set! limits.pack.max-object-bytes-total 5)
      (match (fails-on (& (Http)) (& pin) limits (plan.v1-limits) never).error
        [(Pack (ObjectLimit)) unit]
        [_ (io.panic "pack object bound lost")]))
    (script! false 0 (& body))
    (let
      [limits (acquire.default-limits)]
      (set! limits.objects.max-object-bytes 1)
      (match (fails-on (& (Http)) (& pin) limits (plan.v1-limits) never).error
        [(ObjectVerification) unit]
        [_ (io.panic "verified object bound lost")]))
    ;; Redirects fail closed, as the transport and discovery fixtures cover.
    (script! false 0 (& body))
    (set! status-line "302 Found")
    (set! extra-header "Location: http://example.test/elsewhere.git\r\n")
    (respond!)
    (match (fails (& pin) (plan.v1-limits) never).error
      [(Transport (Redirect)) unit]
      [_ (io.panic "HTTP redirect bound lost")])))

;; Remote text and credentials never reach a coordinator error.
(define (faults) : unit
  (match (http.fault (gh.GitHttpRemoteFailed "fatal: token=secret"))
    [(Remote) unit]
    [_ (io.panic "HTTP remote failure")])
  (match (http.fault (gh.GitHttpAuthentication (gh.GitHttpDiscovery) 401))
    [(Transport (Authentication)) unit]
    [_ (io.panic "HTTP authentication failure")])
  (match (ssh_session.fault (gs.GitSshRemoteFailed "fatal: secret"))
    [(Remote) unit]
    [_ (io.panic "SSH remote failure")])
  (match (ssh_session.fault (gs.GitSshExitSignal "KILL"))
    [(Transport (ExitStatus)) unit]
    [_ (io.panic "SSH exit failure")]))

(define (run) : i64
  (for [kind (iterator.range 0 3)]
    (agree false kind)
    (agree true kind))
  (failures)
  (lookup-failures)
  (cumulative-wire-limits)
  (tighter-caps)
  (checkout-bounds)
  (faults)
  42)