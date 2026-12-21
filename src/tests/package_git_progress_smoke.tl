;; Drive the package connector, exchange and writer with a monotonic clock
;; under test control. Most responses close their connection; the reuse
;; scenario keeps discovery open for the listing request.
(import git_protocol_tests as script)
(import git_acquire_core as acquire)
(import stdlib.fs)
(import git_object_core as git)
(import git_checkout_materialize_core as writer)
(import package_git_refs as refs)
(import stdlib.byte_buf)
(import git_pkt_line_core as pkt)
(import stdlib.fs_rooted as rooted)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.net)
(import stdlib.net.url)
(import stdlib.str_cat)
(import stdlib.string)
(import stdlib.test)

(defenum Scenario
  (Slow)
  (Stall)
  (CancelBeforeConnect)
  (CancelConnect)
  (TimeoutConnect)
  (CancelWait)
  (IdleWriter)
  (CancelWriter)
  (DiscoveryReconnect)
  (DiscoveryReuse))

(defstruct Peer
  (now i64)
  (opened i64)
  (closed i64)
  (offset i64)
  (writes i64)
  (staged-ms i64)
  (requests i64)
  (target i64))

(define (discovery-gap? [scenario : Scenario]) : bool
  (or (= scenario (DiscoveryReconnect)) (= scenario (DiscoveryReuse))))

(define (hex-size [value : i64]) : String
  (let
    [digits : String "0123456789abcdef"]
    [out : String ""]
    [left : i64 value]
    (while true
      (set!
        out
        (str_cat.str-cat (string.substring (& digits) (% left 16) 1) out))
      (set! left (/ left 16))
      (when (= left 0) (return out)))
    out))

;; One commit, tree and blob from the repository in docs/git-http-transport.md.
(define (commit-id) : String
  "f8b5a0a4a14b1c03b92881af972930cd93adf4a6")

;; Keep the recorded bytes independent of the HTTP harness, whose write
;; callback saves request text in globals outside the checkout arena.
(define (fixture-pack) : byte_buf.ByteBuf
  (let
    [hex
      (str_cat.str-cat
        "5041434b00000002000000039407789c75ca310e83300c05d03da7f0dee5933ac1962ac4"
        "555ce2a80c1009b9f7e704bcf9c5e54e1babe8dcb37695490df6ad52d066cf99f95d2036"
        "59d65692fde3372e0afac4ea0b29d72a2c00bd00206de338f6087f1e699c9e6e3e201e8e"
        "ad01789c33343030333151486470ddd9bccf6cbb0d7bc79d397bb6e7ec6ef853bd211c00"
        "987d0cb833789ccbc8e40200021700dc0cdf63038937614872eb6dcd5302a7844169822a")]
    [size (/ (string.string-length (& hex)) 2)]
    [data (byte_buf.from-array (__tl_make-array u8 size))]
    (for [i (iterator.range 0 size)]
      (let
        [high (git.git-object-hex-digit (git.git-object-byte (& hex) (* 2 i)))]
        [low
          (git.git-object-hex-digit (git.git-object-byte (& hex) (+ (* 2 i) 1)))]
        (set! (array-ref data.slots i) (cast (+ (* high 16) low) : u8))))
    data))

(define (chunked-discovery [close? : bool]) : String
  (let
    [body (script.gp-v2-ls-advert)]
    (str_cat.str-cat
      "HTTP/1.1 200 OK\r\n"
      (if close?
        "Connection: close\r\n"
        "")
      "Content-Type: application/x-git-upload-pack-advertisement\r\n"
      "Transfer-Encoding: chunked\r\n\r\n"
      (hex-size (string.string-length (& body)))
      "\r\n"
      body
      "\r\n0\r\n\r\n")))

(define (response [index : i64] [scenario : Scenario]) : String
  (if (and (= index 1) (discovery-gap? scenario))
    (chunked-discovery (!= scenario (DiscoveryReuse)))
    (let
      [body
        (cond
          [(= index 1) (script.gp-v2-ls-advert)]
          [(= index 2)
            (str_cat.str-cat
              (script.gp-line (str_cat.str-cat (commit-id) " refs/heads/main"))
              (pkt.git-pkt-flush))]
          [(= index 3)
            (let
              [data (fixture-pack)]
              (str_cat.str-cat
                (script.gp-line "shallow-info")
                (script.gp-line (str_cat.str-cat "shallow " (commit-id)))
                (pkt.git-pkt-delim)
                (script.gp-line "packfile")
                (script.gp-band
                  1
                  (byte_buf.bytes-to-string (byte_buf.as-bytes (& data))))
                (pkt.git-pkt-flush)))]
          [else (io.panic "unexpected checkout retry")])]
      (str_cat.str-cat
        "HTTP/1.1 200 OK\r\nConnection: close\r\nContent-Type: application/x-git-upload-pack-"
        (if (= index 1)
          "advertisement"
          "result")
        "\r\nContent-Length: "
        (string.int->string (string.string-length (& body)))
        "\r\n\r\n"
        body))))

(unsafe
  (define (dispatch
    [peer : (MutPtr Peer)]
    [scenario : Scenario]
    [request : net.NetRequest]
    [buffer : byte_buf.ByteBuf]) : net.NetReply
    (unsafe
      (match request.operation
        [(Create)
          (set! (deref peer).opened (+ (deref peer).opened 1))
          (when (= scenario (TimeoutConnect)) (set! (deref peer).now 10000))
          (when (= scenario (CancelConnect)) (set! (deref peer).now 600000))
          (when
            (and
              (= scenario (DiscoveryReconnect))
              (= (deref peer).opened 2)
              (= (deref peer).requests 1))
            (set! (deref peer).now (+ (deref peer).now 2000)))
          (set! (deref peer).offset 0)
          (set! (deref peer).writes 0)
          (net.NetReply (net.Created (deref peer).opened) buffer 1)]
        [(Close)
          (set! (deref peer).closed (+ (deref peer).closed 1))
          (net.NetReply (net.Complete) buffer 1)]
        [(Write)
          (when
            (and
              (>= buffer.len 4)
              (or
                (and
                  (= (cast (array-ref buffer.slots 0) : i64) 71)
                  (= (cast (array-ref buffer.slots 1) : i64) 69)
                  (= (cast (array-ref buffer.slots 2) : i64) 84)
                  (= (cast (array-ref buffer.slots 3) : i64) 32))
                (and
                  (= (cast (array-ref buffer.slots 0) : i64) 80)
                  (= (cast (array-ref buffer.slots 1) : i64) 79)
                  (= (cast (array-ref buffer.slots 2) : i64) 83)
                  (= (cast (array-ref buffer.slots 3) : i64) 84))))
            (set! (deref peer).requests (+ (deref peer).requests 1))
            (set! (deref peer).offset 0)
            (set! (deref peer).writes 0)
            (when
              (and (= scenario (DiscoveryReuse)) (= (deref peer).requests 2))
              (set! (deref peer).now (+ (deref peer).now 2000))))
          (set! (deref peer).writes (+ (deref peer).writes 1))
          (net.NetReply (net.Data buffer.len false) buffer 1)]
        [(Read)
          ;; During an upload the exchange probes before writing the body.
          (when
            (or
              (and
                (or (= scenario (Stall)) (= scenario (CancelWait)))
                (> (deref peer).offset 0))
              (and (> (deref peer).requests 1) (< (deref peer).writes 2)))
            (return (net.NetReply (net.Blocked) buffer 1)))
          (let
            [data (response (deref peer).requests scenario)]
            [total (string.string-length (& data))]
            [gap (and (discovery-gap? scenario) (= (deref peer).requests 1))]
            [prefix (- total 5)]
            [start (deref peer).offset]
            (when
              (and
                gap
                (>= start prefix)
                (< start total)
                (or
                  (= (deref peer).target 0)
                  (< (deref peer).now (deref peer).target)))
              (return (net.NetReply (net.Blocked) buffer 1)))
            (let
              [n : i64 (- total start)]
              (when (> n 61) (set! n 61))
              (when
                (and gap (< start prefix) (> (+ start n) prefix))
                (set! n (- prefix start)))
              (for [i (iterator.range 0 n)]
                (set!
                  (array-ref buffer.slots i)
                  (cast (string.string-ref (& data) (+ start i)) : u8)))
              (set! buffer.len n)
              (set! (deref peer).offset (+ start n))
              (unless
                (and gap (>= start prefix))
                (set! (deref peer).now (+ (deref peer).now 240000)))
              (when
                (and
                  gap
                  (= (deref peer).offset prefix)
                  (= (deref peer).target 0))
                (set! (deref peer).target (+ (deref peer).now 599000)))
              (net.NetReply (net.Data n false) buffer 1)))]
        [(WaitRead)
          (let
            [gap (and (discovery-gap? scenario) (= (deref peer).requests 1))]
            [total (string.string-length (& (response 1 scenario)))]
            (when
              (and gap (= (deref peer).offset (- total 5)))
              (when
                (> (deref peer).target (deref peer).now)
                (set! (deref peer).now (deref peer).target))
              (return (net.NetReply (net.Complete) buffer 1))))
          (set! (deref peer).now (+ (deref peer).now 150000))
          (net.NetReply (net.Blocked) buffer 1)]
        [_ (io.panic "unexpected checkout socket operation")]))))

(define (run-checkout [scenario : Scenario]) : String
  (let
    [path
      (match (fs.try-create-temp-dir-in "." "git-progress")
        [(OkIoString path) path]
        [_ (io.panic "create stage")])]
    [file (str_cat.str-cat (string.copy (& path)) "/a")]
    [state (Peer 0 0 0 0 0 0 0 0)]
    [report (acquire.new-report)]
    [peer
      (unsafe
        (ptr-addr-of state))]
    [adapter
      (net.NetAdapter
        0
        (lambda ([_context : i64]) : i64
          (unsafe
            (deref peer).now))
        (lambda ([_context : i64]
          [req : net.NetRequest]
          [buffer : byte_buf.ByteBuf]) : net.NetReply
          (unsafe
            (dispatch peer scenario req buffer))))]
    [repository
      (match (url.parse-http-url
        "http://127.0.0.1/a/b.git"
        (url.default-url-limits))
        [(HttpUrlOk value) value]
        [_ (io.panic "fixture URL")])]
    [result
      (with
        ([stage
            (rooted.open-root (& path) rooted.never-cancelled)
            rooted.drop-directory]
          [pins (writer.new-identities) writer.drop-identities])
        (refs.checkout-pin!
          (& (refs.Unloaded))
          repository
          (git.Branch "refs/heads/main")
          (writer.Target (& stage) (&mut pins))
          (lambda ([at : writer.Poll]) : (Tuple bool i64)
            (unsafe
              (cond
                [(and (= scenario (Slow)) (= at (Advanced)))
                  (set!
                    (deref peer).staged-ms
                    (+ (deref peer).staged-ms 400000))
                  (set! (deref peer).now (+ (deref peer).now 400000))]
                [(and
                  (= at (Advanced))
                  (or (= scenario (IdleWriter)) (= scenario (CancelWriter))))
                  (set!
                    (deref peer).staged-ms
                    (+ (deref peer).staged-ms 600000))
                  (set! (deref peer).now (+ (deref peer).now 600000))]
                [else unit])
              (tuple
                (or
                  (= scenario (CancelBeforeConnect))
                  (and (= scenario (CancelConnect)) (> (deref peer).opened 0))
                  (and (= scenario (CancelWait)) (>= (deref peer).now 840000))
                  (and (= scenario (CancelWriter)) (= at (Advanced))))
                (deref peer).now)))
          ;; Dispatch uses only the operation and token, never keeps the
          ;; request, and finishes before this frame releases the peer.
          (lambda () : refs.CheckoutSockets
            (unsafe
              (refs.checkout-sockets adapter)))
          (&mut report)
          (lambda ([_event : acquire.Event]) : unit
            unit)))]
    [message
      (match result
        [(Ok id _ _)
          (test.assert-true
            (fs.regular-file-matches? (& file) 3 false)
            "file size or mode")
          (match (io.try-read-file (& file))
            [(OkIoBytes content)
              (test.assert-string-eq
                (& (byte_buf.bytes-to-string (byte_buf.as-bytes (& content))))
                "hi\n"
                "file bytes")]
            [_ (io.panic "read file")])
          id]
        [(Err reason) (refs.checkout-message reason)])]
    (match (fs.try-remove-file-if-exists (& file))
      [(OkIoUnit) unit]
      [_ (io.panic "remove file")])
    (match (fs.try-remove-dir (& path))
      [(OkIoUnit) unit]
      [_ (io.panic "remove stage")])
    (test.assert-i64-eq state.closed state.opened "closed every connection")
    (when
      (= scenario (CancelBeforeConnect))
      (test.assert-i64-eq state.opened 0 "cancelled before opening a socket"))
    (when
      (or (= scenario (IdleWriter)) (= scenario (CancelWriter)))
      (test.assert-i64-eq state.staged-ms 600000 "stopped at the first lookup"))
    (when
      (= scenario (Slow))
      (test.assert-i64-eq
        state.opened
        3
        "discovery, listing and fetch reconnected")
      (test.assert-true
        (> state.staged-ms 600000)
        "writer crossed its initial deadline"))
    (when
      (or (= scenario (Stall)) (= scenario (CancelWait)))
      (test.assert-i64-eq state.now 840000 "600 seconds since the first read"))
    (when
      (= scenario (DiscoveryReconnect))
      (test.assert-i64-eq state.requests 3 "three requests after reconnect"))
    (when
      (= scenario (DiscoveryReuse))
      (test.assert-i64-eq state.requests 3 "three requests on reused discovery")
      (test.assert-i64-eq state.opened 2 "discovery shared its connection"))
    message))

(test
  package-git-slow-checkout
  (test.assert-string-eq
    (& (run-checkout (Slow)))
    (& (commit-id))
    "continued while receiving bytes"))

(test
  package-git-idle-checkout
  (test.assert-string-eq
    (& (run-checkout (Stall)))
    "timed out fetching the checkout"
    "idle read"))

(test
  package-git-cancel-connect
  (test.assert-string-eq
    (& (run-checkout (CancelBeforeConnect)))
    "checkout cancelled"
    "cancel before connect")
  (test.assert-string-eq
    (& (run-checkout (CancelConnect)))
    "checkout cancelled"
    "cancel during connect"))

(test
  package-git-timeout-connect
  (test.assert-string-eq
    (& (run-checkout (TimeoutConnect)))
    "timed out fetching the checkout"
    "connector phase timeout"))

(test
  package-git-cancel-wait
  (test.assert-string-eq
    (& (run-checkout (CancelWait)))
    "checkout cancelled"
    "cancel at idle expiry"))

(test
  package-git-discovery-terminator-reconnect
  (test.assert-string-eq
    (& (run-checkout (DiscoveryReconnect)))
    (& (commit-id))
    "final discovery byte renewed before reconnecting"))

(test
  package-git-discovery-terminator-reuse
  (test.assert-string-eq
    (& (run-checkout (DiscoveryReuse)))
    (& (commit-id))
    "final discovery byte renewed before reusing the connection"))

(test
  package-git-writer-stop
  (test.assert-string-eq
    (& (run-checkout (IdleWriter)))
    "timed out fetching the checkout"
    "writer expiry")
  (test.assert-string-eq
    (& (run-checkout (CancelWriter)))
    "checkout cancelled"
    "writer cancel at idle expiry"))