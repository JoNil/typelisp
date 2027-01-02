;; Loopback smart HTTP v2 for package pins. Only the server runs upload-pack.
;; A request for /OWNER/NAME.git serves the repository that a line
;; `OWNER/NAME<TAB>PATH` of ROOT/routes names, else ROOT/git/OWNER/NAME when
;; that directory exists, and ROOT/d otherwise.
;; Each request gets a fresh connection. A raw GET or POST file in the
;; fixture root replaces that response, including framing, for fault tests.
;; A FETCH file replaces only fetch responses, and a decimal `fetch-limit`
;; cuts each fetch payload to that many bytes inside valid HTTP framing.
(import stdlib.byte_buf)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.net)
(import stdlib.net.ip)
(cfg (not windows) (import stdlib.net_linux as sockets))
(cfg windows (import stdlib.net_windows as sockets))
(import stdlib.process)
(import stdlib.str_cat)
(import stdlib.string)
(import stdlib.time)

(define idle-ms : i64
  120000)

(define (never?) : bool
  false)

(define (limits [deadline : i64]) : net.NetLimits
  (net.NetLimits (net.Deadline deadline) never? 1048576))

;; The first offset of NEEDLE in TEXT at or after START, or -1.
(define (find [text : (& str)] [needle : (& str)] [start : i64]) : i64
  (let
    [last : i64 (- (string.string-length text) (string.string-length needle))]
    [at : i64 start]
    (while (<= at last)
      (when (string.is-string-prefix-at text needle at) (return at))
      (set! at (+ at 1)))
    -1))

(define (lower [text : (& str)]) : String
  (let
    [out (byte_buf.new)]
    (for [i (iterator.range 0 (string.string-length text))]
      (let
        [c : u8 (cast (string.string-ref text i) : u8)]
        (set!
          out
          (byte_buf.push
            out
            (if (and (>= c (cast 65 : u8)) (<= c (cast 90 : u8)))
              (+ c (cast 32 : u8))
              c)))))
    (byte_buf.to-string out)))

(define (append-text! [path : (& str)] [text : (& str)]) : unit
  (let
    [old : String
      (match (io.try-read-file path)
        [(OkIoBytes data) (byte_buf.to-string data)]
        [(ErrIoBytes _) ""])]
    [joined : String (str_cat.str-cat old (string.copy text))]
    (io.write-file path (byte_buf.str-as-bytes (& joined)))))

;; The offset just past the blank line ending a header block, or -1.
(define (head-end [text : (& str)]) : i64
  (let
    [crlf : i64 (find text "\r\n\r\n" 0)]
    [lf : i64 (find text "\n\n" 0)]
    (cond
      [(and (>= crlf 0) (or (< lf 0) (< crlf lf))) (+ crlf 4)]
      [(>= lf 0) (+ lf 2)]
      [else -1])))

;; The trimmed value of header NAME (lowercase) in HEAD, or "".
(define (header [head : (& str)] [name : (& str)]) : String
  (let
    [folded : String (lower head)]
    [key : String (str_cat.str-cat "\n" (string.copy name) ":")]
    [at : i64 (find (& folded) (& key) 0)]
    (if (< at 0)
      ""
      (let
        [start : i64 (+ at (string.string-length (& key)))]
        [end : i64 (string.index-of-byte head start (cast 10 : u8))]
        (string.trim
          (&
            (string.substring
              head
              start
              (-
                (if (< end 0)
                  (string.string-length head)
                  end)
                start))))))))

(define (read-request [stream : (&mut net.TcpStream)] [deadline : i64]) : String
  (let
    [data (byte_buf.new)]
    [chunk (byte_buf.from-array (__tl_make-array u8 65536))]
    [wanted : i64 -1]
    (while true
      (when
        (>= wanted 0)
        (when (>= data.len wanted) (return (byte_buf.to-string data))))
      (let
        [r
          (net.tcp-stream-read!
            stream
            (byte_buf.as-mut-bytes (&mut chunk))
            0
            65536
            (limits deadline))]
        (when
          (or (not (net.status-ok? r.status)) r.eof? (= r.count 0))
          (return (byte_buf.to-string data)))
        (for [i (iterator.range 0 r.count)]
          (set! data (byte_buf.push data (byte_buf.ref (& chunk) i))))
        (when
          (< wanted 0)
          (let
            [text : String
              (byte_buf.bytes-to-string (byte_buf.as-bytes (& data)))]
            [end : i64 (head-end (& text))]
            (when
              (>= end 0)
              (let
                [length : String
                  (header
                    (& (string.substring (& text) 0 end))
                    "content-length")]
                (set!
                  wanted
                  (+
                    end
                    (if (string.eq (& length) "")
                      0
                      (string.>int (& length)))))))))))
    ""))

(define (send-all
  [stream : (&mut net.TcpStream)]
  [text : (& text str)]
  [deadline : i64]) : unit
  (let
    [view (byte_buf.str-as-bytes text)]
    [n (byte_buf.bytes-length view)]
    (when
      (> n 0)
      (let
        [_sent (net.tcp-stream-write-all! stream view 0 n (limits deadline))]
        unit))))

(define (route [root : (& str)] [key : (& str)]) : String
  (let
    [table : String
      (match (io.try-read-file (& (fs.path-join root "routes")))
        [(OkIoBytes data) (byte_buf.to-string data)]
        [(ErrIoBytes _) ""])]
    [prefix : String (str_cat.str-cat (string.copy key) "\t")]
    [at : i64 0]
    (while (< at (string.string-length (& table)))
      (let
        [end : i64 (string.index-of-byte (& table) at (cast 10 : u8))]
        [stop : i64
          (if (< end 0)
            (string.string-length (& table))
            end)]
        (when
          (string.is-string-prefix-at (& table) (& prefix) at)
          (let
            [from : i64 (+ at (string.string-length (& prefix)))]
            (return (string.substring (& table) from (- stop from)))))
        (set! at (+ stop 1))))
    ""))

(define (repository [root : (& str)] [line : (& str)]) : String
  (let
    [start : i64 (+ (string.index-of-byte line 0 (cast 47 : u8)) 1)]
    [end : i64 (find line ".git/" start)]
    (if (<= end start)
      (fs.path-join root "d")
      (let
        [key : String (string.substring line start (- end start))]
        [routed : String (route root (& key))]
        [named : String (fs.path-join (& (fs.path-join root "git")) (& key))]
        (cond
          [(not (string.eq (& routed) "")) routed]
          [(io.file-exists? (string.copy (& named))) named]
          [else (fs.path-join root "d")])))))

(define (fetch-marker [root : (& str)] [name : (& str)] [count : i64]) : String
  (fs.path-join
    root
    (& (str_cat.str-cat (string.copy name) "-" (string.int->string count)))))

(define (pause! [root : (& str)]) : unit
  (let
    [counter : String (fs.path-join root "fetch-count")]
    [count : i64
      (+
        (match (io.try-read-file (& counter))
          [(OkIoBytes data)
            (string.>int (& (string.trim (& (byte_buf.to-string data)))))]
          [(ErrIoBytes _) 0])
        1)]
    (write-text! (& counter) (& (string.int->string count)))
    (when
      (io.file-exists? (fetch-marker root "fetch-pause" count))
      (let
        [release (fetch-marker root "fetch-release" count)]
        [tries : i64 0]
        (write-text! (& (fetch-marker root "fetch-paused" count)) "paused\n")
        (while (and
          (not (io.file-exists? (string.copy (& release))))
          (< tries 1200))
          (match (time.sleep-ms 50)
            [OkTimeUnit unit]
            [(ErrTimeUnit _) unit])
          (set! tries (+ tries 1)))))))

(define (reply [git : (& str)] [root : (& str)] [request : (& str)] [end : i64]) : String
  (let
    [get? (string.is-string-prefix-at request "GET " 0)]
    [method
      (if get?
        "GET"
        "POST")]
    [line-end (string.index-of-byte request 0 (cast 13 : u8))]
    [line (string.substring request 0 line-end)]
    [served-root (repository root (& line))]
    [head (string.substring request 0 end)]
    [body (string.substring request end (- (string.string-length request) end))]
    [version (header (& head) "git-protocol")]
    [post?
      (and
        (not get?)
        (or
          (string.contains (& line) "/git-upload-pack ")
          (string.contains (& line) "/git-upload-pack?")))]
    [fetch?
      (and
        post?
        (or
          (string.is-string-prefix-at (& body) "0012command=fetch\n" 0)
          ;; Git may omit the trailing LF of the v2 fetch command line.
          (string.is-string-prefix-at (& body) "0011command=fetch" 0))
        (not (string.contains (& body) "command=ls-refs")))]
    [listing?
      (and
        (string.eq (& version) "version=2")
        (if get?
          (and
            (string.contains (& line) "/info/refs?")
            (string.contains (& line) "service=git-upload-pack "))
          (or
            fetch?
            (and
              post?
              (string.is-string-prefix-at (& body) "0014command=ls-refs\n" 0)
              (not (string.contains (& body) "command=fetch"))))))]
    (append-text!
      (& (fs.path-join root "requests"))
      (&
        (str_cat.str-cat
          (cond [(not listing?) "UNEXPECTED "] [fetch? "FETCH "] [else ""])
          line
          "\n")))
    (unless
      listing?
      (return "HTTP/1.1 400 Bad Request\r\nContent-Length: 0\r\n\r\n"))
    (match (io.try-read-file
      (&
        (fs.path-join
          root
          (if fetch?
            (string.copy "FETCH")
            (string.copy method)))))
      [(OkIoBytes raw) (return (byte_buf.to-string raw))]
      [(ErrIoBytes _) unit])
    (when fetch? (pause! root))
    (let
      [repo (process.args-single served-root)]
      [args
        (process.args-cons
          "upload-pack"
          (process.args-cons
            "--stateless-rpc"
            (if get?
              (process.args-cons "--advertise-refs" repo)
              repo)))]
      [command
        (process.command-with-stdin
          (process.command-with-env-list
            (process.command (string.copy git) args)
            (process.env-cons "GIT_PROTOCOL" version (process.env-empty)))
          body)]
      [served
        (match (process.output command)
          [(OkProcessOutput output)
            ;; A refused want ends upload-pack after its ERR packet. A
            ;; missing repository answers like a forge: not found.
            (unless
              (or fetch? (= (process.output-status (& output)) 0))
              (return "HTTP/1.1 404 Not Found\r\nContent-Length: 0\r\n\r\n"))
            (process.output-stdout (& output))]
          [(ErrProcessOutput error) (io.panic (process.error-message error))])]
      [limit : String
        (match (io.try-read-file (& (fs.path-join root "fetch-limit")))
          [(OkIoBytes text) (string.trim (& (byte_buf.to-string text)))]
          [(ErrIoBytes _) ""])]
      [payload
        (if (or (not fetch?) (string.eq (& limit) ""))
          served
          (string.substring (& served) 0 (string.>int (& limit))))]
      (str_cat.str-cat
        "HTTP/1.1 200 OK\r\nContent-Type: application/x-git-upload-pack-"
        (if get?
          "advertisement"
          "result")
        "\r\nConnection: close\r\nContent-Length: "
        (string.int->string (string.string-length (& payload)))
        "\r\n\r\n"
        payload))))

(define (serve!
  [stream : (&mut net.TcpStream)]
  [git : (& str)]
  [root : (& str)]) : unit
  (let
    [deadline (+ (sockets.now-ms 0) idle-ms)]
    [request (read-request stream deadline)]
    [end (head-end (& request))]
    (when
      (>= end 0)
      (send-all stream (& (reply git root (& request) end)) deadline))))

(define (write-text! [path : (& str)] [text : (& str)]) : unit
  (io.write-file path (byte_buf.str-as-bytes text)))

;; Point the user configuration at ORIGIN. An existing JSON object without an
;; origin keeps its other preferences.
(define (configured [path : (& str)] [origin : (& str)]) : String
  (let
    [old : String
      (match (io.try-read-file path)
        [(OkIoBytes data) (string.trim (& (byte_buf.to-string data)))]
        [(ErrIoBytes _) ""])]
    [key : String
      (str_cat.str-cat "\"github-refs-origin\":\"" (string.copy origin) "\"")]
    (if (and
      (string.is-string-prefix-at (& old) "{" 0)
      (> (string.string-length (& old)) 2)
      (not (string.contains (& old) "github-refs-origin")))
      (str_cat.str-cat
        "{"
        key
        ","
        (string.substring (& old) 1 (- (string.string-length (& old)) 1))
        "\n")
      (str_cat.str-cat "{\"version\":1," key "}\n"))))

(define (serve-root [git : (& str)] [root : (& str)]) : i64
  (let
    [config (fs.path-join root "config/typelisp/config.json")]
    (match (net.tcp-listener-bind
      (sockets.adapter)
      (net.V4 (net.SocketAddrV4 (ip.ipv4 127 0 0 1) 0))
      (limits (+ (sockets.now-ms 0) idle-ms)))
      [(ListenerError _) 1]
      [(ListenerOk socket)
        (with
          ([listener socket net.cleanup-tcp-listener])
          (match (net.tcp-listener-local-address! (&mut listener))
            [(Address addr)
              (let
                [origin : String
                  (str_cat.str-cat
                    "http://127.0.0.1:"
                    (string.int->string (net.socket-addr-port addr)))]
                (write-text! (& config) (& (configured (& config) (& origin))))
                (write-text!
                  (& (fs.path-join root "origin"))
                  (& (str_cat.str-cat (string.copy (& origin)) "\n")))
                (write-text!
                  (& (str_cat.str-cat (string.copy root) "/ready"))
                  "ready\n"))]
            [(AddressError _) (return 1)])
          (while true
            (match (net.tcp-listener-accept!
              (&mut listener)
              (limits (+ (sockets.now-ms 0) idle-ms)))
              [(AcceptOk peer _)
                (with
                  ([stream peer net.cleanup-tcp-stream])
                  (serve! (&mut stream) git root))]
              [(AcceptError failure)
                (match failure.kind
                  [(TimedOut) unit]
                  [_
                    (io.print-error
                      (str_cat.str-cat
                        "git fixture server accept failed: "
                        (match failure.kind
                          [(Canceled) "canceled"]
                          [(Closed) "closed"]
                          [(Interrupted) "interrupted"]
                          [(WorkExhausted) "work exhausted"]
                          [(AdapterCorrupt) "adapter corrupt"]
                          [_ "error"])
                        " (code "
                        (string.int->string failure.code)
                        ")\n"))
                    (return 1)])]))
          0)])))

;; Wait up to ten seconds for ROOT/ready and remove it, so that the next
;; `ready` on ROOT sees only a server started after this one.
(define (ready [root : (& str)]) : i64
  (let
    [ready : String (str_cat.str-cat (string.copy root) "/ready")]
    [tries : i64 0]
    (while (< tries 200)
      (when
        (io.file-exists? (string.copy (& ready)))
        (match (fs.try-remove-file-if-exists (& ready))
          [OkIoUnit (return 0)]
          [(ErrIoUnit _) (return 1)]))
      (match (time.sleep-ms 50)
        [OkTimeUnit unit]
        [(ErrTimeUnit _) unit])
      (set! tries (+ tries 1)))
    (io.print-error "git fixture server did not start\n")
    1))

(define (main) : i64
  (if (= (io.arg-count) 2)
    (ready (& (io.arg 1)))
    (serve-root (& (io.arg 1)) (& (io.arg 2)))))