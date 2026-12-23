;; Buffered stdin: with no argument, run each mode below in a child with its own
;; stdin bytes. A child exits 42 when its assertions hold.
(import stdlib.byte_buf)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.process)
(import stdlib.str_cat)
(import stdlib.string)
(import stdlib.test)
(import stdlib.thread)
(import (thread.handle i64) as ti)

;: Must match the buffer size in `stdlib/io.tl` for the boundary cases to bite.
(define refill-size : i64
  65536)
(define long-size : i64
  200000)
(define worker-lines : i64
  20000)

(define (expect [read : io.StdinRead] [text : (& str)] [eof : bool]) : unit
  (test.assert-bool-eq (io.stdin-read-eof? (& read)) eof "read eof")
  (let
    [actual : String (byte_buf.to-string (io.stdin-read-buffer read))]
    (test.assert-i64-eq
      (string-length (& actual))
      (string-length text)
      "length")
    (test.assert-true (string.eq (& actual) text) "bytes")))

;: Bytes that never contain a newline and do not repeat at any refill stride.
(define (pattern [size : i64]) : String
  (let
    [buf : byte_buf.ByteBuf (byte_buf.with-capacity size)]
    (for [i (iterator.range 0 size)]
      (set! buf (byte_buf.push buf (cast (+ 32 (% (* i 7) 191)) : u8))))
    (byte_buf.to-string buf)))

(define (mixed-input) : String
  (str_cat.str-cat
    (pattern (- refill-size 6))
    "\n0123456789\ntail\n"
    (pattern long-size)))

;; The second line straddles the first refill. The large read starts with
;; buffered bytes and continues past them.
(define (mode-mixed) : unit
  (let
    [first : io.StdinRead (io.stdin-read-line)]
    (expect (io.stdin-read-bytes 3) "012" false)
    (with-scratch (expect (io.stdin-read-line) "3456789" false))
    (expect (io.stdin-read-bytes 5) "tail\n" false)
    (let
      [rest : String (pattern long-size)]
      (expect
        (io.stdin-read-bytes 150000)
        (& (string.substring (& rest) 0 150000))
        false)
      (test.assert-false (io.stdin-at-eof?) "bytes remain")
      (expect
        (io.stdin-read-bytes 100000)
        (& (string.substring (& rest) 150000 50000))
        true))
    ;; An early result still holds its own bytes after later refills.
    (expect first (& (pattern (- refill-size 6))) false)))

;; The first refill happens inside a scope whose arena is gone by the next read.
(define (mode-long) : unit
  (with-scratch (expect (io.stdin-read-line) "first" false))
  (let
    [text : String (pattern long-size)]
    (expect (io.stdin-read-line) (& text) false))
  (test.assert-false (io.stdin-at-eof?) "last line remains")
  (expect (io.stdin-read-line) "z" true)
  (expect-end))

;: End of input stays reported by every reader.
(define (expect-end) : unit
  (for [_i (iterator.range 0 2)]
    (test.assert-true (io.stdin-at-eof?) "at eof")
    (expect (io.stdin-read-line) "" true)
    (expect (io.stdin-read-bytes 0) "" true)
    (expect (io.stdin-read-bytes 4) "" true)
    (expect (io.stdin-read-bytes long-size) "" true)))

(define (mode-terminated) : unit
  (test.assert-false (io.stdin-at-eof?) "first line")
  (expect (io.stdin-read-line) "a" false)
  (test.assert-false (io.stdin-at-eof?) "blank line")
  (expect (io.stdin-read-line) "" false)
  (test.assert-false (io.stdin-at-eof?) "last line")
  (expect (io.stdin-read-line) "b" false)
  (expect-end))

(define (mode-unterminated) : unit
  (expect (io.stdin-read-line) "a" false)
  (test.assert-false (io.stdin-at-eof?) "last line")
  (expect (io.stdin-read-line) "b" true)
  (expect-end))

;: One NUL byte, which string literals cannot spell.
(define (nul) : String
  (byte_buf.to-string (byte_buf.push (byte_buf.new) (cast 0 : u8))))

(define (mode-binary) : unit
  (expect (io.stdin-read-line) (& (str_cat.str-cat "a" (nul) "b\r")) false)
  (expect (io.stdin-read-line) "\r" false)
  (expect (io.stdin-read-line) (& (nul)) false)
  (expect-end))

(define (worker-line [index : i64]) : String
  (str_cat.str-cat
    (string.int->string index)
    ":"
    (string.int->string (* index 7919))))

;: Read lines until the end. Returns the line count and the index sum in one
;: word, or -1 after a split line.
(define (worker) : i64
  (let
    [total : i64 0]
    (while true
      (let
        [read : io.StdinRead (io.stdin-read-line)]
        (when read.eof (return total))
        (let
          [line : String (byte_buf.to-string (io.stdin-read-buffer read))]
          [colon : i64 (string.index-of-byte (& line) 0 (cast ':' : u8))]
          (when (< colon 1) (return -1))
          (let
            [index : i64 (string.>int (& (string.substring (& line) 0 colon)))]
            (unless (string.eq (& line) (& (worker-line index))) (return -1))
            (set! total (+ total (+ 4294967296 index)))))))
    total))

(define (mode-threads) : unit
  (match (ti.spawn
    (lambda () : i64
      (worker)))
    [(ti.I64SpawnOk other)
      (let
        [mine : i64 (worker)]
        [sum : i64 (+ mine (ti.join-value-or (ti.join other) 0))]
        (test.assert-i64-eq
          sum
          (+
            (* worker-lines 4294967296)
            (/ (* worker-lines (- worker-lines 1)) 2))
          "every line read once"))]
    [(ti.I64SpawnErr message) (io.panic message)]))

(define (threads-input) : String
  (let
    [buf : byte_buf.ByteBuf (byte_buf.new)]
    (for [i (iterator.range 0 worker-lines)]
      (set! buf (byte_buf.append-string buf (worker-line i)))
      (set! buf (byte_buf.push buf (cast 10 : u8))))
    (byte_buf.to-string buf)))

(define (run-mode [mode : String] [input : String]) : unit
  (let
    [label : String (string.copy (& mode))]
    (test.assert-true
      (process.result-output-eq?
        (process.output
          (process.command-with-stdin
            (process.command (io.arg 0) (process.args-single mode))
            input))
        42
        ""
        "")
      label)))

(define (main) : i64
  (if (> (io.arg-count) 1)
    (let
      [mode : String (io.arg 1)]
      (cond
        [(string.eq (& mode) "mixed") (mode-mixed)]
        [(string.eq (& mode) "long") (mode-long)]
        [(string.eq (& mode) "terminated") (mode-terminated)]
        [(string.eq (& mode) "unterminated") (mode-unterminated)]
        [(string.eq (& mode) "empty") (expect-end)]
        [(string.eq (& mode) "binary") (mode-binary)]
        [(string.eq (& mode) "threads") (mode-threads)]
        [else (io.panic "unknown mode")]))
    (begin
      (run-mode "mixed" (mixed-input))
      (run-mode "long" (str_cat.str-cat "first\n" (pattern long-size) "\nz"))
      (run-mode "terminated" "a\n\nb\n")
      (run-mode "unterminated" "a\nb")
      (run-mode "empty" "")
      (run-mode "binary" (str_cat.str-cat "a" (nul) "b\r\n\r\n" (nul) "\n"))
      (run-mode "threads" (threads-input))))
  42)