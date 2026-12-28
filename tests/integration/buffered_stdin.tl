;# Buffered reader over shared stdin (stdlib.io.buffered.stdin-reader).
;# With no argument, spawns one child per mode with controlled stdin bytes.
;# Each child exits 42 when all assertions hold. Works on Linux and Windows.
(import stdlib.byte_buf)
(import stdlib.format)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.io.buffered)
(import stdlib.process)
(import stdlib.str_cat)
(import stdlib.string)

(define long-size : i64
  70000)

(define (expect [ok? : bool] [code : i64]) : unit
  (unless ok? (io.platform-exit code)))

(define (nul) : String
  (byte_buf.to-string (byte_buf.push (byte_buf.new) (cast 0 : u8))))

;: Bytes containing no LF and non-repeating across 64 KiB refill boundaries.
(define (pattern [size : i64]) : String
  (let
    [buf : byte_buf.ByteBuf (byte_buf.with-capacity size)]
    [i : i64 0]
    (while (< i size)
      (set! buf (byte_buf.push buf (cast (+ 33 (% (* i 7) 90)) : u8)))
      (set! i (+ i 1)))
    (byte_buf.to-string buf)))

;: Format a `BufReader` result: "E" at EOF, "P" on IoInvalidPath, "F" on other
;: errors, else the bytes wrapped in brackets.
(define (show-read [read : io.ResultIoRead]) : String
  (match read
    [(ErrIoRead err)
      (match err
        [(IoInvalidPath _) "P"]
        [_ "F"])]
    [(OkIoRead got)
      (if got.eof
        "E"
        (format.format "[{}]" (byte_buf.to-string got.bytes)))]))

;: Unified loop over any `BufReader` (`file-reader` or `stdin-reader`).
(define (drain-lines [reader : (&mut buffered.BufReader)]) : String
  (let
    [out : String ""]
    [done : bool false]
    (while (not done)
      (match (buffered.read-line reader)
        [(ErrIoRead _)
          (set! out (string.append out "F"))
          (set! done true)]
        [(OkIoRead got)
          (if got.eof
            (begin
              (set! out (string.append out "E"))
              (set! done true))
            (set!
              out
              (string.append
                out
                (format.format "[{}]" (byte_buf.to-string got.bytes)))))]))
    (string.append out (show-read (buffered.read-line reader)))))

(define (expect-read-eq
  [read : io.ResultIoRead]
  [want : (& str)]
  [want-eof : bool]
  [code : i64]) : unit
  (match read
    [(ErrIoRead _) (io.platform-exit code)]
    [(OkIoRead got)
      (expect (= got.eof want-eof) code)
      (let
        [actual : String (byte_buf.to-string got.bytes)]
        (expect (= (string-length (& actual)) (string-length want)) code)
        (expect (string.eq (& actual) want) code))]))

(define (expect-stdin-eq
  [read : io.StdinRead]
  [want : (& str)]
  [want-eof : bool]
  [code : i64]) : unit
  (expect (= (io.stdin-read-eof? (& read)) want-eof) code)
  (let
    [actual : String (byte_buf.to-string (io.stdin-read-buffer read))]
    (expect (= (string-length (& actual)) (string-length want)) code)
    (expect (string.eq (& actual) want) code)))

(define (expect-invalid-path [read : io.ResultIoRead] [code : i64]) : unit
  (expect (string.eq (show-read read) "P") code))

(define (mode-empty) : unit
  (let
    [in (buffered.stdin-reader)]
    (expect-read-eq (buffered.read-bytes (&mut in) 0) "" false 1)
    (expect-invalid-path (buffered.read-bytes (&mut in) -1) 2)
    (expect-read-eq (buffered.read-line (&mut in)) "" true 3)
    (expect-read-eq (buffered.read-line (&mut in)) "" true 4)
    (expect-read-eq (buffered.read-bytes (&mut in) 4) "" true 5)
    (expect-read-eq (buffered.read-bytes (&mut in) 0) "" false 6)
    (expect (io.stdin-at-eof?) 7)
    (buffered.cleanup-buf-reader in)))

(define (mode-lines) : unit
  (let
    [in (buffered.stdin-reader)]
    (expect-read-eq (buffered.read-line (&mut in)) "first" false 10)
    (expect-read-eq (buffered.read-line (&mut in)) "" false 11)
    (expect-read-eq (buffered.read-line (&mut in)) "last" false 12)
    (expect-read-eq (buffered.read-line (&mut in)) "" true 13)
    (expect-read-eq (buffered.read-line (&mut in)) "" true 14)
    (expect (io.stdin-at-eof?) 15)
    (buffered.cleanup-buf-reader in)))

(define (mode-binary-long) : unit
  (let
    [in (buffered.stdin-reader)]
    [long : String (pattern long-size)]
    (expect-read-eq
      (buffered.read-line (&mut in))
      (& (str_cat.str-cat "a" (nul) "b\r"))
      false
      20)
    (expect-read-eq (buffered.read-line (&mut in)) (& (nul)) false 21)
    (expect-read-eq (buffered.read-line (&mut in)) (& long) false 22)
    (expect-read-eq (buffered.read-bytes (&mut in) 0) "" false 23)
    (expect-invalid-path (buffered.read-bytes (&mut in) -5) 24)
    (expect-read-eq (buffered.read-bytes (&mut in) 3) "xyz" false 25)
    (expect-read-eq (buffered.read-bytes (&mut in) 10) "!" false 26)
    (expect-read-eq (buffered.read-bytes (&mut in) 10) "" true 27)
    (expect-read-eq (buffered.read-bytes (&mut in) 0) "" false 28)
    (expect (io.stdin-at-eof?) 29)
    (buffered.cleanup-buf-reader in)))

(define (mode-two-readers) : unit
  (let
    [a (buffered.stdin-reader)]
    [b (buffered.stdin-reader)]
    (expect-read-eq (buffered.read-line (&mut a)) "l0" false 30)
    (expect-read-eq (buffered.read-line (&mut b)) "l1" false 31)
    (expect-read-eq (buffered.read-bytes (&mut a) 2) "ab" false 32)
    (expect-read-eq (buffered.read-bytes (&mut b) 2) "cd" false 33)
    ;; Drop the first reader mid-stream; unread bytes stay in io.stdin-buffer
    ;; and stdin remains open for the second and a later third reader.
    (buffered.cleanup-buf-reader a)
    (expect-read-eq (buffered.read-line (&mut b)) "ef" false 34)
    (expect-read-eq (buffered.read-line (&mut b)) "" false 35)
    (buffered.cleanup-buf-reader b)
    (let
      [c (buffered.stdin-reader)]
      (expect-read-eq (buffered.read-line (&mut c)) "tail" false 36)
      (expect-read-eq (buffered.read-line (&mut c)) "" true 37)
      (expect (io.stdin-at-eof?) 38)
      (buffered.cleanup-buf-reader c))))

(define (mode-interleave-io) : unit
  (let
    [in (buffered.stdin-reader)]
    (expect (not (io.stdin-at-eof?)) 40)
    (expect-read-eq (buffered.read-line (&mut in)) "one" false 41)
    (expect-stdin-eq (io.stdin-read-line) "two" false 42)
    (expect-read-eq (buffered.read-bytes (&mut in) 3) "012" false 43)
    (expect-stdin-eq (io.stdin-read-bytes 3) "345" false 44)
    (expect-read-eq (buffered.read-line (&mut in)) "678" false 45)
    (expect (not (io.stdin-at-eof?)) 46)
    ;; Unterminated final line via BufReader has eof=false, then next read and
    ;; io.stdin-at-eof? both observe permanent EOF.
    (expect-read-eq (buffered.read-line (&mut in)) "end" false 47)
    (expect (io.stdin-at-eof?) 48)
    (expect-read-eq (buffered.read-line (&mut in)) "" true 49)
    (expect-stdin-eq (io.stdin-read-line) "" true 50)
    (buffered.cleanup-buf-reader in)))

(define (mode-unified) : unit
  (let
    [stdin-in (buffered.stdin-reader)]
    [from-stdin : String (drain-lines (&mut stdin-in))]
    (buffered.cleanup-buf-reader stdin-in)
    (expect
      (string.eq
        (& from-stdin)
        (& (str_cat.str-cat "[u1][][a" (nul) "b][u3]EE")))
      60)
    (let
      [path : String "target/buffered-stdin-unified.tmp"]
      [payload : String (str_cat.str-cat "u1\n\na" (nul) "b\nu3")]
      (io.write-file (& path) (byte_buf.str-as-bytes (& payload)))
      (let
        [file-in
          (match (io.file-open path (io.OpenRead))
            [(OkIoFile handle) (buffered.file-reader handle 4)]
            [(ErrIoFile _) (io.panic "buffered_stdin: open failed\n")])]
        [from-file : String (drain-lines (&mut file-in))]
        (buffered.cleanup-buf-reader file-in)
        (let
          [_removed (fs.try-remove-file-if-exists (& path))]
          (expect (string.eq (& from-stdin) (& from-file)) 61))))))

(define (run-mode [mode : String] [input : String]) : unit
  (expect
    (process.result-output-eq?
      (process.output
        (process.command-with-stdin
          (process.command (io.arg 0) (process.args-single mode))
          input))
      42
      ""
      "")
    99))

(define (main) : i64
  (if (> (io.arg-count) 1)
    (let
      [mode : String (io.arg 1)]
      (cond
        [(string.eq (& mode) "empty") (mode-empty)]
        [(string.eq (& mode) "lines") (mode-lines)]
        [(string.eq (& mode) "binary-long") (mode-binary-long)]
        [(string.eq (& mode) "two-readers") (mode-two-readers)]
        [(string.eq (& mode) "interleave-io") (mode-interleave-io)]
        [(string.eq (& mode) "unified") (mode-unified)]
        [else (io.panic "unknown mode\n")]))
    (begin
      (run-mode "empty" "")
      (run-mode "lines" "first\n\nlast")
      (run-mode
        "binary-long"
        (str_cat.str-cat
          "a"
          (nul)
          "b\r\n"
          (nul)
          "\n"
          (pattern long-size)
          "\nxyz!"))
      (run-mode "two-readers" "l0\nl1\nabcdef\n\ntail")
      (run-mode "interleave-io" "one\ntwo\n012345678\nend")
      (run-mode "unified" (str_cat.str-cat "u1\n\na" (nul) "b\nu3"))))
  42)