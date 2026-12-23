;# Buffered writer and reader over files (stdlib.io.buffered). Returns 42, or
;# the number of the first failed check.
(import stdlib.arena)
(import stdlib.byte_buf)
(import stdlib.format)
(import stdlib.io)
(import stdlib.io.buffered)
(import stdlib.string)

(define (test-path) : String
  "target/buffered-io-integration.tmp")

;: The Formatter callback and context a hook retained.
(define retained-context : i64
  0)

;: A value whose Display hook keeps the Formatter context, writes to the outer
;: writer through a second registration and returns.
(defstruct Reentrant
  (:lifetimes w)
  (writer (& w buffered.BufWriter)))

;; lint-allow: function-name-case -- exact nominal suffix is the hook key.
(define (format-write-Reentrant
  [value : (& (Reentrant _))]
  [formatter : (&mut format.Formatter)]) : unit
  (set! retained-context formatter.context)
  (let
    [_nested (format.write! (deref value.writer) "N")]
    unit))

(define (ok? [result : io.ResultIoUnit]) : bool
  (match result
    [(OkIoUnit) true]
    [(ErrIoUnit _) false]))

(define (format-status [result : format.FormatResult]) : i64
  (match result
    [(FormatOk) 0]
    [(FormatErr status) status]))

(define (open [mode : io.OpenMode]) : io.FileHandle
  (match (io.file-open (test-path) mode)
    [(OkIoFile file) file]
    [(ErrIoFile _) (io.panic "buffered_io: open failed\n")]))

(define (writer [capacity : i64]) : buffered.BufWriter
  (buffered.file-writer (open (io.OpenWriteTruncate)) capacity))

(define (reader [contents : String] [capacity : i64]) : buffered.BufReader
  (io.write-file (& (test-path)) (byte_buf.str-as-bytes (& contents)))
  (buffered.file-reader (open (io.OpenRead)) capacity))

(define (file-is? [expected : (& str)]) : bool
  (let
    [contents : String (byte_buf.to-string (io.read-file (test-path)))]
    (string.eq (& contents) expected)))

(define (put! [out : (&mut out buffered.BufWriter)] [text : (& str)]) : bool
  (ok? (buffered.write out (byte_buf.str-as-bytes text))))

;: "E" at end of input, "F" on an error, else the bytes in brackets.
(define (show [read : io.ResultIoRead]) : String
  (match read
    [(ErrIoRead _) "F"]
    [(OkIoRead got)
      (if got.eof
        "E"
        (format.format "[{}]" (byte_buf.to-string got.bytes)))]))

;: Every line of `contents`, through the first end of input and one more read.
(define (lines [contents : String] [capacity : i64]) : String
  (let
    [in (reader contents capacity)]
    [out : String ""]
    [text : String ""]
    (while (not (string.eq (& text) "E"))
      (set! text (show (buffered.read-line (&mut in))))
      (set! out (string.append out text)))
    (set! out (string.append out (show (buffered.read-line (&mut in)))))
    (buffered.cleanup-buf-reader in)
    out))

;: The bytes of a read that must succeed.
(define (line-bytes [read : io.ResultIoRead]) : byte_buf.ByteBuf
  (match read
    [(OkIoRead got) got.bytes]
    [(ErrIoRead _) (io.panic "buffered_io: read failed\n")]))

;: Write and read back the lines `a NUL b` and `NUL`, four bytes and one.
(define (nul-bytes-kept?) : bool
  (let
    [nul : u8 (cast 0 : u8)]
    [data : byte_buf.ByteBuf (byte_buf.from-string "a")]
    (set! data (byte_buf.push data nul))
    (set! data (byte_buf.append-string data "b\n"))
    (set! data (byte_buf.push data nul))
    (let
      [out (writer 2)]
      [written? : bool
        (ok? (buffered.write (&mut out) (byte_buf.as-bytes (& data))))]
      [finished? : bool (ok? (buffered.finish out))]
      [in (buffered.file-reader (open (io.OpenRead)) 2)]
      [first : byte_buf.ByteBuf (line-bytes (buffered.read-line (&mut in)))]
      [second : byte_buf.ByteBuf (line-bytes (buffered.read-line (&mut in)))]
      (buffered.cleanup-buf-reader in)
      (and
        written?
        finished?
        (= (byte_buf.len (& first)) 3)
        (= (byte_buf.ref (& first) 1) nul)
        (= (byte_buf.len (& second)) 1)
        (= (byte_buf.ref (& second) 0) nul)))))

;: Leave early with unwritten bytes; cleanup must write them.
(define (early-return [stop? : bool]) : i64
  (let
    [out (writer 64)]
    [_kept : bool (put! (&mut out) "early")]
    (when stop? (buffered.cleanup-buf-writer out) (return 1))
    (buffered.cleanup-buf-writer out)
    2))

;: Consume the writer inside an operand of its own `format.write!`.
(define (close-in-operand [out : buffered.BufWriter]) : i64
  (if (ok? (buffered.finish out))
    7
    8))

;: End the test with status `check` unless `passed?`.
(define (expect [passed? : bool] [check : i64]) : unit
  (unless passed? (io.platform-exit check)))

;: A writer of `capacity` holds a short write until it finishes.
(define (default-size? [capacity : i64]) : bool
  (let
    [out (writer capacity)]
    [written? : bool (put! (&mut out) "held")]
    [held? : bool (file-is? "")]
    [finished? : bool (ok? (buffered.finish out))]
    (and written? held? finished? (file-is? "held"))))

(define (check-writer) : unit
  (let
    [out (writer 4)]
    [long : String "0123456789abcdef"]
    ;; Larger than the buffer, an exact multiple, empty, and a partial tail.
    (expect (put! (&mut out) (& long)) 1)
    (expect (file-is? (& long)) 2)
    (expect (put! (&mut out) "") 3)
    (expect (put! (&mut out) "ghi") 4)
    (expect (file-is? (& long)) 5)
    (expect (ok? (buffered.flush (&mut out))) 6)
    (expect (file-is? "0123456789abcdefghi") 7)
    (expect (put! (&mut out) "j") 8)
    (expect (ok? (buffered.finish out)) 9)
    (expect (file-is? "0123456789abcdefghij") 10))
  ;; Zero and negative capacities select the default size.
  (expect (default-size? 0) 11)
  (expect (default-size? -7) 12)
  (expect (= (early-return true) 1) 15)
  (expect (file-is? "early") 16))

(define (check-arena) : unit
  (let
    [out (writer 32)]
    [last : i64 9999]
    [before : i64 (arena.tl_region_mark)]
    [i : i64 0]
    ;; The writer predates the arena each line is formatted in, and nothing a
    ;; line allocates stays behind.
    (while (<= i last)
      (with-arena
        line
        (let
          [status : i64 (format-status (format.writeln! out "{} {:>4}" i "x"))]
          (expect (= status 0) 20)))
      (+= i 1))
    (expect (= (arena.tl_region_mark) before) 21)
    (expect (ok? (buffered.finish out)) 22))
  (let
    [in (buffered.file-reader (open (io.OpenRead)) 32)]
    [i : i64 0]
    [good? : bool true]
    [before : i64 (arena.tl_region_mark)]
    (while (< i 10000)
      (with-arena
        line
        (let
          [want : String (format.format "[{}    x]" i)]
          [got : String (show (buffered.read-line (&mut in)))]
          (unless (string.eq (& want) (& got)) (set! good? false))))
      (+= i 1))
    (expect (= (arena.tl_region_mark) before) 23)
    (unless
      (string.eq (show (buffered.read-line (&mut in))) "E")
      (set! good? false))
    (buffered.cleanup-buf-reader in)
    (expect good? 24)))

(define (check-format) : unit
  ;; A nested write to the same writer ends the outer registration.
  (let
    [out (writer 64)]
    [nested : i64
      (format-status (format.writeln! out "a{}b" (Reentrant (& out))))]
    (expect (= nested 86) 30)
    (expect
      (= (buffered.format-write-raw-BufWriter retained-context "late") 86)
      31)
    (expect (= (format-status (format.writeln! out "{}" 5)) 0) 32)
    (expect (ok? (buffered.finish out)) 33)
    (expect (file-is? "aN5\n") 34))
  ;; An operand that finishes the writer leaves nothing to write to.
  (let
    [out (writer 64)]
    [status : i64
      (format-status (format.write! out "x{}" (close-in-operand out)))]
    (expect (= status 86) 35)
    (expect (file-is? "") 36)))

(define (check-reader) : unit
  (expect (string.eq (lines "" 8) "EE") 40)
  (expect (string.eq (lines "\n" 8) "[]EE") 41)
  (expect (string.eq (lines "a\n\nlast" 8) "[a][][last]EE") 42)
  (expect (string.eq (lines "a\nlast\n" 8) "[a][last]EE") 43)
  ;; Lines longer than the buffer, with the LF on both sides of a refill.
  (expect
    (string.eq
      (lines "0123456789\nabc\nabcd\nz" 4)
      "[0123456789][abc][abcd][z]EE")
    44)
  (expect (string.eq (lines "one\ntwo" 1) "[one][two]EE") 45)
  (expect (string.eq (lines "one\ntwo" 0) "[one][two]EE") 46)
  (expect (nul-bytes-kept?) 47)
  (let
    [in (reader "0123456789" 4)]
    [parts : String
      (format.format
        "{}{}{}{}{}{}"
        (show (buffered.read-bytes (&mut in) 0))
        (show (buffered.read-bytes (&mut in) 7))
        (show (buffered.read-bytes (&mut in) -1))
        (show (buffered.read-bytes (&mut in) 7))
        (show (buffered.read-bytes (&mut in) 7))
        (show (buffered.read-bytes (&mut in) 0)))]
    (buffered.cleanup-buf-reader in)
    (expect (string.eq (& parts) "[][0123456]F[789]E[]") 48)))

(define (check-errors) : unit
  ;; Files opened for the other direction fail on first host use, and stay
  ;; failed.
  (let
    [in (buffered.file-reader (open (io.OpenWriteTruncate)) 8)]
    [first : String (show (buffered.read-line (&mut in)))]
    [second : String (show (buffered.read-bytes (&mut in) 1))]
    (buffered.cleanup-buf-reader in)
    (expect (and (string.eq (& first) "F") (string.eq (& second) "F")) 50))
  (let
    [out (buffered.file-writer (open (io.OpenRead)) 4)]
    (expect (put! (&mut out) "ab") 51)
    (expect (not (put! (&mut out) "cd")) 52)
    (expect (not (put! (&mut out) "")) 53)
    (expect (not (ok? (buffered.flush (&mut out)))) 54)
    (expect (= (format-status (format.write! out "x")) 38) 55)
    ;; The caller has seen the error, so cleanup must not end the process.
    (buffered.cleanup-buf-writer out))
  (let
    [out (buffered.file-writer (open (io.OpenRead)) 4)]
    (expect (put! (&mut out) "ab") 56)
    (expect (not (ok? (buffered.finish out))) 57)))

(define (main) : i64
  (check-writer)
  (check-arena)
  (check-format)
  (check-reader)
  (check-errors)
  42)