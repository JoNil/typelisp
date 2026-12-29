;; One caller for both native targets. The runner gives each pair a fresh tree.
(import stdlib.byte_buf)
(import stdlib.fs)
(import stdlib.fs_rooted as rooted)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.string)
(cfg linux (import stdlib.fs_rooted_linux as native))
(cfg windows (import stdlib.fs_rooted_windows as native))

(define (cancel) : bool
  true)

(define (close-count) : i64
  (cfg
    windows
    native.test-close-count
    (native.linux-rooted-test-call-count
      native.fs-linux-rooted-syscall-kind-close)))

(define (closed? [outcome : rooted.Outcome]) : bool
  (match outcome
    [(Closed) true]
    [_ false]))

(define (write-file
  [file : (&mut rooted.File)]
  [length : i64]
  [executable : bool]
  [cancel-check : (-> bool)]) : rooted.Finished
  (let
    [contents : String "payload"]
    (rooted.finish!
      file
      (byte_buf.str-as-bytes (& contents))
      length
      (if executable
        rooted.ExecutableFile
        rooted.RegularFile)
      true
      cancel-check)))

(define (no-write [dir : (& rooted.Directory)]) : bool
  (with
    ([file
        (rooted.create-file dir "early" rooted.never-cancelled)
        rooted.drop-file])
    (return (rooted.ok? (rooted.file-status (& file)).operation))))

(define (finish-tests [dir : (& rooted.Directory)]) : i64
  (let
    [before : i64 (close-count)]
    (with
      ([file
          (rooted.create-file dir "length" rooted.never-cancelled)
          rooted.drop-file])
      (let
        [r : rooted.Finished
          (write-file (&mut file) 8 false rooted.never-cancelled)]
        (unless
          (and
            (rooted.ok? r.status.close)
            (match r.status.operation
              [(LengthMismatch) true]
              [_ false])
            (match (rooted.file-status (& file)).operation
              [(LengthMismatch) true]
              [_ false])
            (closed? (rooted.close-file! (&mut file))))
          (return 11))))
    (with
      ([file
          (rooted.create-file dir "cancelled" rooted.never-cancelled)
          rooted.drop-file])
      (let
        [r : rooted.Finished (write-file (&mut file) 7 false cancel)]
        (unless
          (and
            (match r.status.operation
              [(Cancelled) true]
              [_ false])
            (rooted.ok? r.status.close))
          (return 12))))
    (with
      ([file
          (rooted.create-file dir "fault" rooted.never-cancelled)
          rooted.drop-file])
      (unless (rooted.ok? (rooted.file-status (& file)).operation) (return 13))
      (cfg
        windows
        (native.inject! native.FlushAndClose)
        (native.linux-rooted-test-fail-on!
          native.fs-linux-rooted-syscall-kind-close
          (+ (close-count) 1)
          5))
      (let
        [r : rooted.Finished
          (write-file (&mut file) 8 false rooted.never-cancelled)]
        (cfg windows (native.inject! native.Normal))
        (unless
          (and
            (match r.status.operation
              [(LengthMismatch) true]
              [_ false])
            (match r.status.close
              [(CloseFailure) true]
              [_ false])
            (closed?
              (write-file (&mut file) 7 false rooted.never-cancelled).status.operation))
          (return 14))))
    (with
      ([file
          (rooted.create-file dir "unfinished" rooted.never-cancelled)
          rooted.drop-file])
      (unless
        (and
          (rooted.ok? (rooted.file-status (& file)).operation)
          (rooted.ok? (rooted.close-file! (&mut file)))
          (closed? (rooted.close-file! (&mut file))))
        (return 19)))
    (unless (and (no-write dir) (= (close-count) (+ before 5))) (return 15))
    0))

(define (component-tests [dir : (& rooted.Directory)]) : i64
  (let
    [contents : byte_buf.ByteBuf
      (byte_buf.push
        (byte_buf.push (byte_buf.new) (cast 65 : u8))
        (cast 255 : u8))]
    [invalid : String (byte_buf.to-string contents)]
    [long : byte_buf.ByteBuf (byte_buf.with-capacity 256)]
    [index : i64 0]
    (while (< index 256)
      (set! long (byte_buf.push long (cast 65 : u8)))
      (+= index 1))
    (with
      ([file
          (rooted.create-file dir (& invalid) rooted.never-cancelled)
          rooted.drop-file])
      (unless
        (match (rooted.file-status (& file)).operation
          [(InvalidUtf8 offset) (= offset 1)]
          [_ false])
        (return 16)))
    (let
      [long-name : String (byte_buf.to-string long)]
      (with
        ([child
            (rooted.create-directory dir (& long-name) rooted.never-cancelled)
            rooted.drop-directory])
        (unless
          (match (rooted.directory-status (& child)).operation
            [(NameTooLong) true]
            [_ false])
          (return 17)))
      (cfg
        linux
        (with
          ([root
              (rooted.open-root (& long-name) rooted.never-cancelled)
              rooted.drop-directory])
          (unless
            (match (rooted.directory-status (& root)).operation
              [(NameTooLong) true]
              [_ false])
            (return 20)))))
    (with
      ([file
          (rooted.create-file
            dir
            (cfg windows "leaf:part" "leaf/part")
            rooted.never-cancelled)
          rooted.drop-file])
      (unless
        (match (rooted.file-status (& file)).operation
          [(InvalidComponent) true]
          [_ false])
        (return 18)))
    0))

(define (contents-match? [path : (& str)] [expected : (& str)]) : bool
  (match (io.try-read-file path)
    [(OkIoBytes bytes)
      (let
        [contents : String (byte_buf.to-string bytes)]
        (string.eq (& contents) expected))]
    [(ErrIoBytes _) false]))

(define (parent-identity-tests
  [claim : (& rooted.Directory)]
  [original : (& rooted.Directory)]) : i64
  (when (!= (fs.rename-status "claim/child" "claim/intermediate") 0) (return 3))
  (with
    ([replacement
        (rooted.create-directory claim "child" rooted.never-cancelled)
        rooted.drop-directory])
    (unless
      (rooted.ok? (rooted.directory-status (& replacement)).operation)
      (return 21))
    (when
      (!= (fs.rename-status "claim/intermediate" "claim/moved") 0)
      (return 22))
    ;; The former name still belongs to the replacement when the first caller creates.
    (with
      ([first
          (rooted.create-file original "regular" rooted.never-cancelled)
          rooted.drop-file]
        [id (rooted.empty-file-identity) rooted.drop-file-identity])
      (unless
        (rooted.ok?
          (rooted.record-file! (&mut id) original "regular" (& first)).operation)
        (return 61))
      (when (!= (fs.rename-status "claim/child" "claim/second") 0) (return 23))
      (with
        ([second
            (rooted.create-file
              (& replacement)
              "regular"
              rooted.never-cancelled)
            rooted.drop-file])
        (let
          [r : rooted.Finished
            (write-file (&mut first) 7 false rooted.never-cancelled)]
          (unless (and (rooted.finished? r) (not r.executable)) (return 6)))
        (let
          [data : String "second owner"]
          [bytes (byte_buf.str-as-bytes (& data))]
          (unless
            (rooted.finished?
              (rooted.finish!
                (&mut second)
                bytes
                (length bytes)
                rooted.PrivateFile
                true
                rooted.never-cancelled))
            (return 24)))
        (let
          [same (rooted.file-at original "regular" (& id))]
          [other (rooted.file-at (& replacement) "regular" (& id))]
          (unless
            (and
              (rooted.ok? same.operation)
              (rooted.ok? same.close)
              (not (rooted.ok? other.operation))
              (rooted.ok? other.close))
            (return 62)))
        ;; A failed observation close must not be hidden by a matching ID.
        (cfg
          windows
          (native.inject! native.FlushAndClose)
          (native.linux-rooted-test-fail-on!
            native.fs-linux-rooted-syscall-kind-close
            (+ (close-count) 1)
            5))
        (let
          [fault (rooted.file-at original "regular" (& id))]
          (cfg windows (native.inject! native.Normal))
          (unless
            (and
              (rooted.ok? fault.operation)
              (match fault.close
                [(CloseFailure) true]
                [_ false]))
            (return 63)))
        (let
          [released (rooted.close-file-identity! (&mut id))]
          (unless
            (and
              (cfg windows (closed? released) (rooted.ok? released))
              (closed? (rooted.close-file-identity! (&mut id))))
            (return 64))))))
  (if (and
    (contents-match? "claim/moved/regular" "payload")
    (contents-match? "claim/second/regular" "second owner"))
    0
    25))

(define (cancel-scan [step : fs.RootedReadStep]) : bool
  (match step
    [(ReadPage) true]
    [_ false]))

(define pages : i64
  0)
(define names-checked : i64
  0)

(define (scan-until
  [dir : (& rooted.Directory)]
  [limit : i64]
  [page : i64]
  [name : i64]) : rooted.Listing
  (set! pages 0)
  (set! names-checked 0)
  (rooted.list-directory
    dir
    65536
    limit
    (lambda ([step : fs.RootedReadStep]) : bool
      (match step
        [(ReadPage)
          (+= pages 1)
          (= pages page)]
        [(CheckName)
          (+= names-checked 1)
          (= names-checked name)]
        [_ false]))))

(define (stopped? [scan : (& rooted.Listing)] [cancelled : bool]) : bool
  (and
    (match scan.status.operation
      [(Cancelled) cancelled]
      [(LengthMismatch) (not cancelled)]
      [_ false])
    (match scan.status.close
      [(Ok) true]
      [_ false])
    (= scan.count 0)
    (string.eq (& scan.names) "")))

;; The names alone exceed one 32 KiB page on both hosts. A zero budget
;; must stop at the first real name, before the next page can cancel.
(define (page-tests [parent : (& rooted.Directory)]) : i64
  (with
    ([dir
        (rooted.create-directory parent "pages" rooted.never-cancelled)
        rooted.drop-directory])
    (let
      [empty (scan-until (& dir) 0 0 1)]
      (unless
        (and
          (rooted.ok? empty.status.operation)
          (rooted.ok? empty.status.close)
          (= empty.count 0)
          (= names-checked 0))
        (return 83)))
    (for [i (iterator.range 0 192)]
      (let
        [part "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"]
        [name
          (string.concat4-borrowed
            (& part)
            (& part)
            (& part)
            (& (string.int->string i)))]
        (with
          ([file
              (rooted.create-file (& dir) (& name) rooted.never-cancelled)
              rooted.drop-file])
          (unless
            (and
              (rooted.ok? (rooted.file-status (& file)).operation)
              (rooted.ok? (rooted.close-file! (&mut file))))
            (return 84)))))
    (unless
      (and
        (stopped? (& (scan-until (& dir) 0 2 0)) false)
        (= pages 1)
        (= names-checked 1))
      (return 85))
    (unless
      (and
        (stopped? (& (scan-until (& dir) 192 2 0)) true)
        (= pages 2)
        (> names-checked 0)
        (< names-checked 192))
      (return 86))
    (unless
      (and
        (stopped? (& (scan-until (& dir) 192 0 2)) true)
        (= names-checked 2)
        (= pages 1))
      (return 87))
    (unless
      (and
        (stopped? (& (scan-until (& dir) 191 0 0)) false)
        (> pages 1)
        (= names-checked 192))
      (return 88))
    (for [_i (iterator.range 0 2)]
      (let
        [all (scan-until (& dir) 192 0 0)]
        (unless
          (and
            (rooted.ok? all.status.operation)
            (rooted.ok? all.status.close)
            (= all.count 192)
            (= names-checked 192)
            (> pages 1))
          (return 89))))
    (let
      [removed (rooted.remove-owned-tree! parent "pages" (&mut dir))]
      (if (and (rooted.ok? removed.operation) (rooted.ok? removed.close))
        0
        90))))

;; Portable unlink-entry! and remove-empty-directory! operate on one direct
;; child without traversal and reject wrong kinds and non-empty directories.
(define (remove-entry-tests [parent : (& rooted.Directory)]) : i64
  (with
    ([dir
        (rooted.create-directory parent "rmcheck" rooted.never-cancelled)
        rooted.drop-directory])
    (unless
      (rooted.ok? (rooted.directory-status (& dir)).operation)
      (return 95))
    (unless (no-write (& dir)) (return 96))
    (unless (rooted.ok? (rooted.close-directory! (&mut dir))) (return 103)))
  ;; Release the create-directory handle first: on Windows it holds DELETE,
  ;; which conflicts with the non-delete-sharing open used by entry removal.
  (let
    [wrong (rooted.unlink-entry! parent "rmcheck" rooted.never-cancelled)]
    (unless
      (and
        (match wrong.operation
          [(WrongKind) true]
          [_ false])
        (cfg windows (rooted.ok? wrong.close) (closed? wrong.close)))
      (return 97)))
  (let
    [not-empty
      (rooted.remove-empty-directory! parent "rmcheck" rooted.never-cancelled)]
    (unless
      (and
        (match not-empty.operation
          [(IoFailure) true]
          [_ false])
        (cfg windows (rooted.ok? not-empty.close) (closed? not-empty.close)))
      (return 98)))
  (with
    ([dir
        (rooted.reopen-directory parent "rmcheck" rooted.never-cancelled)
        rooted.drop-directory])
    (unless
      (rooted.ok? (rooted.directory-status (& dir)).operation)
      (return 95))
    (let
      [wrong-file
        (rooted.remove-empty-directory! (& dir) "early" rooted.never-cancelled)]
      (unless
        (match wrong-file.operation
          [(WrongKind) true]
          [_ false])
        (return 99)))
    (let
      [cancelled (rooted.unlink-entry! (& dir) "early" cancel)]
      (unless
        (match cancelled.operation
          [(Cancelled) true]
          [_ false])
        (return 100)))
    (let
      [unlinked (rooted.unlink-entry! (& dir) "early" rooted.never-cancelled)]
      (unless
        (and
          (rooted.ok? unlinked.operation)
          (cfg windows (rooted.ok? unlinked.close) (closed? unlinked.close)))
        (return 101)))
    (let
      [missing (rooted.unlink-entry! (& dir) "early" rooted.never-cancelled)]
      (unless
        (match missing.operation
          [(NotFound) true]
          [_ false])
        (return 102)))
    (unless (rooted.ok? (rooted.close-directory! (&mut dir))) (return 103)))
  (let
    [cancelled-dir (rooted.remove-empty-directory! parent "rmcheck" cancel)]
    (unless
      (match cancelled-dir.operation
        [(Cancelled) true]
        [_ false])
      (return 104)))
  (let
    [removed
      (rooted.remove-empty-directory! parent "rmcheck" rooted.never-cancelled)]
    (unless
      (and
        (rooted.ok? removed.operation)
        (cfg windows (rooted.ok? removed.close) (closed? removed.close)))
      (return 105)))
  (let
    [missing
      (rooted.remove-empty-directory! parent "rmcheck" rooted.never-cancelled)]
    (if (match missing.operation
      [(NotFound) true]
      [_ false])
      0
      106)))

;; The retained directory has moved twice. Reading it must neither visit the
;; replacement nor advance the next scan (including after a failed scan).
(define (listing-tests [dir : (& rooted.Directory)]) : i64
  (let
    [before (close-count)]
    [limited (rooted.list-directory dir 15 1 rooted.continue-read)]
    (unless
      (and
        (match limited.status.operation
          [(LengthMismatch) true]
          [_ false])
        (rooted.ok? limited.status.close))
      (return 71))
    (cfg
      windows
      (native.inject! native.FlushAndClose)
      (native.linux-rooted-test-fail-on!
        native.fs-linux-rooted-syscall-kind-close
        (+ (close-count) 1)
        5))
    (let
      [stopped (rooted.list-directory dir 15 2 cancel-scan)]
      (cfg windows (native.inject! native.Normal))
      (unless
        (and
          (match stopped.status.operation
            [(Cancelled) true]
            [_ false])
          (match stopped.status.close
            [(CloseFailure) true]
            [_ false]))
        (return 72)))
    (let
      [short (rooted.list-directory dir 14 2 rooted.continue-read)]
      (unless
        (and
          (match short.status.operation
            [(LengthMismatch) true]
            [_ false])
          (rooted.ok? short.status.close))
        (return 73)))
    (let
      [i : i64 0]
      (while (< i 2)
        (let
          [scan (rooted.list-directory dir 15 2 rooted.continue-read)]
          [names (fs.read-dir-split scan.names (cast 0 : char))]
          [a (fs.string-vector-get (& names) 0 "")]
          [b (fs.string-vector-get (& names) 1 "")]
          (unless
            (and
              (rooted.ok? scan.status.operation)
              (rooted.ok? scan.status.close)
              (= scan.count 2)
              (or
                (and (string.eq (& a) "regular") (string.eq (& b) "é😀"))
                (and (string.eq (& b) "regular") (string.eq (& a) "é😀"))))
            (return 74)))
        (+= i 1)))
    (if (= (close-count) (+ before 5))
      0
      75)))

(cfg
  linux
  (define (fail-next! [kind : i64] [code : i64]) : unit
    (native.linux-rooted-test-fail-on!
      kind
      (+ (native.linux-rooted-test-call-count kind) 1)
      code)))

;; The inventory cannot infer corruption from a transient open or stat.
;; Resolution conflicts and an actual non-file remain physical mismatches.
(cfg
  linux
  (define (inspection-errors
    [parent : (& rooted.Directory)]
    [dir : (& rooted.Directory)]) : i64
    (fail-next! native.fs-linux-rooted-syscall-kind-openat 11)
    (with
      ([root (rooted.inspect-root ".") rooted.drop-directory])
      (match (rooted.directory-status (& root)).operation
        [(IoFailure) unit]
        [_ (return 91)]))
    (fail-next! native.fs-linux-rooted-syscall-kind-reopen-directory 11)
    (with
      ([child (rooted.inspect-directory parent "moved") rooted.drop-directory])
      (match (rooted.directory-status (& child)).operation
        [(IoFailure) unit]
        [_ (return 92)]))
    (let
      [errors : (Array i64 4) (array 11 18 40 6)]
      (for [item (& errors)]
        (let
          [code (deref item)]
          (fail-next! native.fs-linux-rooted-syscall-kind-reopen code)
          (with
            ([reader
                (rooted.open-reader dir "regular" rooted.continue-read)
                rooted.drop-reader])
            (let
              [status (rooted.reader-status (& reader))]
              (unless
                (and
                  (closed? status.close)
                  (match status.operation
                    [(IoFailure) (= code 11)]
                    [(UnsafeResolution) (or (= code 18) (= code 40))]
                    [(WrongKind) (= code 6)]
                    [_ false]))
                (return 93)))))))
    (fail-next! native.fs-linux-rooted-syscall-kind-fstat 11)
    (with
      ([reader
          (rooted.open-reader dir "regular" rooted.continue-read)
          rooted.drop-reader])
      (let
        [status (rooted.reader-status (& reader))]
        (unless
          (and
            (match status.operation
              [(IoFailure) true]
              [_ false])
            (rooted.ok? status.close))
          (return 94))))
    0))

;; Change the name after acquisition. Both metadata and bytes must describe
;; the original reader, and a cancelled read must not consume any bytes.
(define (reader-tests [dir : (& rooted.Directory)]) : i64
  (let
    [before (close-count)]
    (with
      ([reader
          (rooted.open-reader dir "regular" rooted.continue-read)
          rooted.drop-reader])
      (unless
        (rooted.ok? (rooted.reader-status (& reader)).operation)
        (return 76))
      (when
        (!= (fs.rename-status "claim/moved/regular" "claim/moved/original") 0)
        (return 77))
      (when
        (!= (fs.rename-status "claim/second/regular" "claim/moved/regular") 0)
        (return 78))
      (let
        [storage (byte_buf.from-array (__tl_make-array u8 8))]
        (unless
          (and
            (rooted.ok?
              (rooted.check-reader (& reader) 7 false rooted.continue-read))
            (not
              (rooted.ok?
                (rooted.check-reader (& reader) 12 false rooted.continue-read)))
            (=
              (rooted.ok?
                (rooted.check-reader (& reader) 7 true rooted.continue-read))
              (cfg windows true false))
            (match (rooted.read-into!
              (&mut reader)
              (byte_buf.as-mut-bytes (&mut storage))
              8
              (lambda ([_step : fs.RootedReadStep]) : bool
                true))
              [(Err (Cancelled)) true]
              [_ false])
            (match (rooted.read-into!
              (&mut reader)
              (byte_buf.as-mut-bytes (&mut storage))
              8
              rooted.continue-read)
              [(Ok count) (= count 7)]
              [_ false])
            (string.eq
              (&
                (byte_buf.bytes-to-string
                  (byte_buf.bytes-slice-view
                    (byte_buf.as-bytes (& storage))
                    0
                    7)))
              "payload")
            (match (rooted.read-into!
              (&mut reader)
              (byte_buf.as-mut-bytes (&mut storage))
              1
              rooted.continue-read)
              [(Ok count) (= count 0)]
              [_ false])
            (rooted.ok? (rooted.close-reader! (&mut reader)))
            (closed? (rooted.close-reader! (&mut reader))))
          (return 79))))
    (when
      (!= (fs.rename-status "claim/moved/regular" "claim/second/regular") 0)
      (return 80))
    (when
      (!= (fs.rename-status "claim/moved/original" "claim/moved/regular") 0)
      (return 81))
    (if (= (close-count) (+ before 1))
      0
      82)))

(define (streaming-tests [parent : (& rooted.Directory)]) : i64
  (with
    ([dir
        (rooted.create-directory parent "stream" rooted.never-cancelled)
        rooted.drop-directory])
    (unless
      (rooted.ok? (rooted.directory-status (& dir)).operation)
      (return 110))
    (let
      [before (close-count)]
      [part-a : String "pay"]
      [part-b : String "load"]
      [other-text : String "different"]
      (with
        ([file
            (rooted.create-file (& dir) "streamed" rooted.never-cancelled)
            rooted.drop-file])
        (unless
          (rooted.ok? (rooted.file-status (& file)).operation)
          (return 111))
        (cfg
          windows
          (native.inject! native.ShortWrite)
          (native.linux-rooted-test-set-write-max! 2))
        (let
          [w1
            (rooted.write-chunk!
              (&mut file)
              (byte_buf.str-as-bytes (& part-a))
              3
              rooted.never-cancelled)]
          [w2
            (rooted.write-chunk!
              (&mut file)
              (byte_buf.str-as-bytes (& part-b))
              4
              rooted.never-cancelled)]
          (cfg
            windows
            (native.inject! native.Normal)
            (native.linux-rooted-test-set-write-max! 0))
          (unless
            (and (rooted.ok? w1) (rooted.ok? w2) (= (close-count) before))
            (return 112)))
        (let
          [sealed
            (rooted.seal!
              (&mut file)
              rooted.ExecutableFile
              true
              rooted.never-cancelled)]
          (unless
            (and
              (rooted.finished? sealed)
              sealed.executable
              (= (close-count) (+ before 1))
              (closed?
                (rooted.write-chunk!
                  (&mut file)
                  (byte_buf.str-as-bytes (& part-a))
                  3
                  rooted.never-cancelled))
              (closed?
                (rooted.seal!
                  (&mut file)
                  rooted.RegularFile
                  false
                  rooted.never-cancelled).status.operation))
            (return 113))))
      ;; Sticky LengthMismatch on write-chunk! leaves handle open until seal!.
      (with
        ([sticky
            (rooted.create-file (& dir) "sticky" rooted.never-cancelled)
            rooted.drop-file])
        (let
          [bad
            (rooted.write-chunk!
              (&mut sticky)
              (byte_buf.str-as-bytes (& part-a))
              4
              rooted.never-cancelled)]
          [second
            (rooted.write-chunk!
              (&mut sticky)
              (byte_buf.str-as-bytes (& part-a))
              3
              rooted.never-cancelled)]
          (unless
            (and
              (match bad
                [(LengthMismatch) true]
                [_ false])
              (match second
                [(LengthMismatch) true]
                [_ false])
              (= (close-count) (+ before 1)))
            (return 114)))
        (let
          [sealed
            (rooted.seal!
              (&mut sticky)
              rooted.RegularFile
              true
              rooted.never-cancelled)]
          (unless
            (and
              (match sealed.status.operation
                [(LengthMismatch) true]
                [_ false])
              (rooted.ok? sealed.status.close)
              (= (close-count) (+ before 2))
              (closed?
                (rooted.seal!
                  (&mut sticky)
                  rooted.RegularFile
                  false
                  rooted.never-cancelled).status.operation))
            (return 115))))
      ;; Cancelled write-chunk! sticks until seal!.
      (with
        ([cancelled-file
            (rooted.create-file (& dir) "cancelled" rooted.never-cancelled)
            rooted.drop-file])
        (let
          [w
            (rooted.write-chunk!
              (&mut cancelled-file)
              (byte_buf.str-as-bytes (& part-a))
              3
              cancel)]
          (unless
            (and
              (match w
                [(Cancelled) true]
                [_ false])
              (= (close-count) (+ before 2)))
            (return 116)))
        (let
          [sealed
            (rooted.seal!
              (&mut cancelled-file)
              rooted.RegularFile
              false
              rooted.never-cancelled)]
          (unless
            (and
              (match sealed.status.operation
                [(Cancelled) true]
                [_ false])
              (rooted.ok? sealed.status.close)
              (= (close-count) (+ before 3)))
            (return 117))))
      ;; Sticky WriteFailure must not be overwritten by a subsequent mismatched
      ;; write-chunk! call (Linux/Windows parity).
      (with
        ([wf-file
            (rooted.create-file
              (& dir)
              "sticky-write-failure"
              rooted.never-cancelled)
            rooted.drop-file])
        (cfg
          windows
          (native.inject! native.ZeroWrite)
          (native.linux-rooted-test-fail-on!
            native.fs-linux-rooted-syscall-kind-write
            (+
              (native.linux-rooted-test-call-count
                native.fs-linux-rooted-syscall-kind-write)
              1)
            5))
        (let
          [w1
            (rooted.write-chunk!
              (&mut wf-file)
              (byte_buf.str-as-bytes (& part-a))
              3
              rooted.never-cancelled)]
          (cfg windows (native.inject! native.Normal))
          (let
            [w2
              (rooted.write-chunk!
                (&mut wf-file)
                (byte_buf.str-as-bytes (& part-a))
                4
                rooted.never-cancelled)]
            [st (rooted.file-status (& wf-file))]
            (unless
              (and
                (match w1
                  [(WriteFailure) true]
                  [_ false])
                (match w2
                  [(WriteFailure) true]
                  [_ false])
                (match st.operation
                  [(WriteFailure) true]
                  [_ false])
                (= (close-count) (+ before 3)))
              (return 123))))
        (let
          [sealed
            (rooted.seal!
              (&mut wf-file)
              rooted.RegularFile
              true
              rooted.never-cancelled)]
          (unless
            (and
              (match sealed.status.operation
                [(WriteFailure) true]
                [_ false])
              (rooted.ok? sealed.status.close)
              (= (close-count) (+ before 4)))
            (return 124))))
      ;; Create a distinct peer file to test negative identity comparison.
      (with
        ([peer
            (rooted.create-file (& dir) "peer" rooted.never-cancelled)
            rooted.drop-file])
        (unless
          (rooted.finished?
            (rooted.finish!
              (&mut peer)
              (byte_buf.str-as-bytes (& other-text))
              9
              rooted.RegularFile
              false
              rooted.never-cancelled))
          (return 118)))
      ;; Snapshot, identity, and rewind checks across independent readers.
      (with
        ([r1
            (rooted.open-reader (& dir) "streamed" rooted.continue-read)
            rooted.drop-reader]
          [r2
            (rooted.open-reader (& dir) "streamed" rooted.continue-read)
            rooted.drop-reader]
          [r3
            (rooted.open-reader (& dir) "peer" rooted.continue-read)
            rooted.drop-reader])
        (let
          [s1 (rooted.reader-snapshot (& r1) rooted.continue-read)]
          [s2 (rooted.reader-snapshot (& r2) rooted.continue-read)]
          [s3 (rooted.reader-snapshot (& r3) rooted.continue-read)]
          [sc
            (rooted.reader-snapshot
              (& r1)
              (lambda ([_step : fs.RootedReadStep]) : bool
                true))]
          [storage (byte_buf.from-array (__tl_make-array u8 16))]
          (unless
            (and
              (rooted.ok? s1.result)
              (= s1.length 7)
              (>= s1.links (cast 1 : u64))
              (cfg
                windows
                (not s1.executable)
                (and s1.executable (= s1.permissions 493)))
              (rooted.ok? s2.result)
              (rooted.ok? s3.result)
              (= s3.length 9)
              (rooted.same-file-identity? (& s1) (& s2))
              (not (rooted.same-file-identity? (& s1) (& s3)))
              (match sc.result
                [(Cancelled) true]
                [_ false])
              (not (rooted.same-file-identity? (& sc) (& s1))))
            (return 119))
          (unless
            (and
              (match (rooted.read-into!
                (&mut r1)
                (byte_buf.as-mut-bytes (&mut storage))
                16
                rooted.continue-read)
                [(Ok count) (= count 7)]
                [_ false])
              (string.eq
                (&
                  (byte_buf.bytes-to-string
                    (byte_buf.bytes-slice-view
                      (byte_buf.as-bytes (& storage))
                      0
                      7)))
                "payload")
              (match (rooted.read-into!
                (&mut r1)
                (byte_buf.as-mut-bytes (&mut storage))
                16
                rooted.continue-read)
                [(Ok count) (= count 0)]
                [_ false])
              (match (rooted.rewind-reader!
                (&mut r1)
                (lambda ([_step : fs.RootedReadStep]) : bool
                  true))
                [(Cancelled) true]
                [_ false])
              (rooted.ok?
                (rooted.rewind-reader! (&mut r1) rooted.continue-read))
              (match (rooted.read-into!
                (&mut r1)
                (byte_buf.as-mut-bytes (&mut storage))
                16
                rooted.continue-read)
                [(Ok count) (= count 7)]
                [_ false])
              (string.eq
                (&
                  (byte_buf.bytes-to-string
                    (byte_buf.bytes-slice-view
                      (byte_buf.as-bytes (& storage))
                      0
                      7)))
                "payload"))
            (return 120))
          (unless
            (and
              (rooted.ok? (rooted.close-reader! (&mut r1)))
              (closed? (rooted.rewind-reader! (&mut r1) rooted.continue-read))
              (closed?
                (rooted.reader-snapshot (& r1) rooted.continue-read).result)
              (not
                (rooted.same-file-identity?
                  (& (rooted.reader-snapshot (& r1) rooted.continue-read))
                  (& s2)))
              (rooted.ok? (rooted.close-reader! (&mut r2)))
              (rooted.ok? (rooted.close-reader! (&mut r3))))
            (return 121)))))
    (let
      [removed (rooted.remove-owned-tree! parent "stream" (&mut dir))]
      (if (and (rooted.ok? removed.operation) (rooted.ok? removed.close))
        0
        122))))

(define (materialize
  [claim : (& rooted.Directory)]
  [dir : (& rooted.Directory)]) : i64
  (let
    [code (parent-identity-tests claim dir)]
    (unless (= code 0) (return code)))
  (with
    ([file
        (rooted.create-file dir "é😀" rooted.never-cancelled)
        rooted.drop-file])
    (unless (rooted.ok? (rooted.file-status (& file)).operation) (return 4))
    (cfg
      windows
      (native.inject! native.ShortWrite)
      (native.linux-rooted-test-set-write-max! 2))
    (let
      [r : rooted.Finished
        (write-file (&mut file) 7 true rooted.never-cancelled)]
      (cfg
        windows
        (native.inject! native.Normal)
        (native.linux-rooted-test-set-write-max! 0))
      (unless (and (rooted.finished? r) r.executable) (return 5))))
  (let
    [list-code (listing-tests dir)]
    [_ (unless (= list-code 0) (return list-code))]
    [page-code (page-tests dir)]
    [_ (unless (= page-code 0) (return page-code))]
    [remove-code (remove-entry-tests dir)]
    [_ (unless (= remove-code 0) (return remove-code))]
    [inspection-code : i64 (cfg linux (inspection-errors claim dir) 0)]
    [_ (unless (= inspection-code 0) (return inspection-code))]
    [read-code (reader-tests dir)]
    [_ (unless (= read-code 0) (return read-code))]
    [stream-code (streaming-tests dir)]
    [_ (unless (= stream-code 0) (return stream-code))]
    [component-code : i64 (component-tests dir)]
    (unless (= component-code 0) (return component-code)))
  (finish-tests dir))

;; True when `name` still names the retained `dir`.
(define (identity?
  [parent : (& rooted.Directory)]
  [name : (& str)]
  [dir : (& rooted.Directory)]) : bool
  (let
    [status : rooted.Status (rooted.directory-at parent name dir)]
    (and (rooted.ok? status.operation) (rooted.ok? status.close))))

;; True when `name` names a directory other than the retained `dir`.
(define (foreign?
  [parent : (& rooted.Directory)]
  [name : (& str)]
  [dir : (& rooted.Directory)]) : bool
  (let
    [status : rooted.Status (rooted.directory-at parent name dir)]
    (and
      (match status.operation
        [(UnsafeResolution) true]
        [_ false])
      (rooted.ok? status.close))))

(define (unsafe-resolution? [outcome : rooted.Outcome]) : bool
  (match outcome
    [(UnsafeResolution) true]
    [_ false]))

(define (absent? [path : (& str)]) : bool
  (match (fs.try-file-kind-no-follow path)
    [(ErrFsFileKind (IoNotFound _)) true]
    [_ false]))

(cfg
  windows
  (unsafe
    (extern (set-cwd [path : (Ptr u8)]) : i32 (:symbol "SetCurrentDirectoryA"))))

(cfg
  windows
  (define (population-tests [root : (& rooted.Directory)]) : i64
    (let
      [rollback : rooted.Outcome rooted.Closed]
      (with
        ([stage
            (rooted.create-population-directory
              root
              "stage"
              (&mut rollback)
              rooted.never-cancelled)
            rooted.drop-directory])
        (unless
          (rooted.ok? (rooted.directory-status (& stage)).operation)
          (return 50))
        (unsafe
          (when
            (= (set-cwd (io.array-const-ptr (io.c-string "stage"))) 0)
            (return 51))
          (when
            (= (set-cwd (io.array-const-ptr (io.c-string ".."))) 0)
            (return 52)))
        (with
          ([nested
              (rooted.create-directory
                (& stage)
                "nested"
                rooted.never-cancelled)
              rooted.drop-directory])
          (unless
            (and
              (rooted.ok? (rooted.directory-status (& nested)).operation)
              (no-write (& nested)))
            (return 53)))
        (unless (identity? root "stage" (& stage)) (return 62))
        ;; Leave a different physical directory at the original name. Both
        ;; mutations must operate on the retained object after the move.
        (when (!= (fs.rename-status "stage" "relocated") 0) (return 54))
        (with
          ([peer
              (rooted.create-directory root "stage" rooted.never-cancelled)
              rooted.drop-directory])
          (unless
            (and
              (rooted.ok? (rooted.directory-status (& peer)).operation)
              (no-write (& peer)))
            (return 55)))
        (unless
          (and
            (foreign? root "stage" (& stage))
            (identity? root "relocated" (& stage)))
          (return 63))
        (let
          [published : rooted.Mutation
            (rooted.publish-directory!
              root
              "stage"
              (&mut stage)
              root
              "published"
              rooted.never-cancelled)]
          (unless
            (and (rooted.ok? published.operation) (rooted.ok? published.close))
            (return 56)))
        (unless (io.file-exists? "published/nested/early") (return 57))
        (let
          [cleared : rooted.Status
            (rooted.remove-owned-tree! root "stage" (&mut stage))]
          (unless
            (and (rooted.ok? cleared.operation) (rooted.ok? cleared.close))
            (return 58)))
        (unless (rooted.ok? (rooted.close-directory! (&mut stage))) (return 59))
        (if (and
          (io.file-exists? "stage/early")
          (match (fs.try-file-kind-no-follow "published")
            [(ErrFsFileKind (IoNotFound _)) true]
            [_ false]))
          0
          60)))))

(cfg
  linux
  (define (population-tests [root : (& rooted.Directory)]) : i64
    (let
      [rollback : rooted.Outcome rooted.Closed]
      (native.linux-rooted-test-reset!)
      (native.linux-rooted-test-fail-on!
        native.fs-linux-rooted-syscall-kind-fchmod
        1
        5)
      (with
        ([stage
            (rooted.create-population-directory
              root
              "stage"
              (&mut rollback)
              rooted.never-cancelled)
            rooted.drop-directory])
        (unless
          (and
            (not (rooted.ok? (rooted.directory-status (& stage)).operation))
            (rooted.ok? rollback)
            (absent? "stage"))
          (return 61)))
      (publication-tests root))))

;; Linux publication renames by name, so a swapped source is refused before
;; the rename, and a source swapped after that check is moved back.
(cfg
  linux
  (define (publication-tests [root : (& rooted.Directory)]) : i64
    (let
      [rollback : rooted.Outcome rooted.Closed]
      (native.linux-rooted-test-reset!)
      (with
        ([stage
            (rooted.create-population-directory
              root
              "stage"
              (&mut rollback)
              rooted.never-cancelled)
            rooted.drop-directory])
        (unless
          (and
            (rooted.ok? (rooted.directory-status (& stage)).operation)
            (identity? root "stage" (& stage)))
          (return 62))
        (when (!= (fs.rename-status "stage" "relocated") 0) (return 63))
        (with
          ([peer
              (rooted.create-directory root "stage" rooted.never-cancelled)
              rooted.drop-directory])
          (unless
            (rooted.ok? (rooted.directory-status (& peer)).operation)
            (return 64)))
        (unless
          (and
            (foreign? root "stage" (& stage))
            (identity? root "relocated" (& stage)))
          (return 65))
        (let
          [refused : rooted.Mutation
            (rooted.publish-directory!
              root
              "stage"
              (&mut stage)
              root
              "published"
              rooted.never-cancelled)]
          (unless
            (and (unsafe-resolution? refused.operation) (absent? "published"))
            (return 66)))
        ;; The hook moves the checked source to publish-original and leaves
        ;; a new directory at relocated before the rename.
        (native.linux-rooted-test-enable-publish-swap!)
        (let
          [swapped : rooted.Mutation
            (rooted.publish-directory!
              root
              "relocated"
              (&mut stage)
              root
              "published"
              rooted.never-cancelled)]
          (unless
            (and
              (native.linux-rooted-test-publish-swap-ok?)
              (unsafe-resolution? swapped.operation)
              (absent? "published")
              (io.file-exists? "relocated")
              (identity? root "publish-original" (& stage)))
            (return 67)))
        (let
          [published : rooted.Mutation
            (rooted.publish-directory!
              root
              "publish-original"
              (&mut stage)
              root
              "published"
              rooted.never-cancelled)]
          (unless
            (and
              (rooted.ok? published.operation)
              (rooted.ok? published.close)
              (identity? root "published" (& stage))
              (absent? "publish-original"))
            (return 68)))
        (if (rooted.ok? (rooted.close-directory! (&mut stage)))
          0
          69)))))

(define reopen-cancel-calls : i64
  0)

(define (cancel-after-open) : bool
  (+= reopen-cancel-calls 1)
  (>= reopen-cancel-calls 2))

(define (reopen-syscalls) : i64
  (cfg
    windows
    0
    (+
      (native.linux-rooted-test-call-count
        native.fs-linux-rooted-syscall-kind-reopen-directory)
      (+
        (native.linux-rooted-test-call-count
          native.fs-linux-rooted-syscall-kind-fstat)
        (native.linux-rooted-test-call-count
          native.fs-linux-rooted-syscall-kind-close)))))

(define (read-component-matches?
  [dir : (& rooted.Directory)]
  [name : (& str)]
  [expected : (& str)]) : bool
  (let
    [want : i64 (string.string-length expected)]
    (with
      ([reader
          (rooted.open-reader dir name rooted.continue-read)
          rooted.drop-reader])
      (unless
        (rooted.ok? (rooted.reader-status (& reader)).operation)
        (return false))
      (unless
        (rooted.ok?
          (rooted.check-reader (& reader) want false rooted.continue-read))
        (return false))
      (let
        [storage (byte_buf.from-array (__tl_make-array u8 (+ want 1)))]
        [read-res
          (rooted.read-into!
            (&mut reader)
            (byte_buf.as-mut-bytes (&mut storage))
            (+ want 1)
            rooted.continue-read)]
        [matched : bool
          (match read-res
            [(Ok count)
              (and
                (= count want)
                (string.eq
                  (&
                    (byte_buf.bytes-to-string
                      (byte_buf.bytes-slice-view
                        (byte_buf.as-bytes (& storage))
                        0
                        count)))
                  expected))]
            [_ false])]
        (and matched (rooted.ok? (rooted.close-reader! (&mut reader))))))))

(define (write-named-file!
  [dir : (& rooted.Directory)]
  [name : (& str)]
  [text : (& str)]) : bool
  (with
    ([file
        (rooted.create-file dir name rooted.never-cancelled)
        rooted.drop-file])
    (unless (rooted.ok? (rooted.file-status (& file)).operation) (return false))
    (let
      [data : String (string.copy text)]
      [bytes (byte_buf.str-as-bytes (& data))]
      (rooted.finished?
        (rooted.finish!
          (&mut file)
          bytes
          (length bytes)
          rooted.RegularFile
          true
          rooted.never-cancelled)))))

(define (reopen-invalid?
  [parent : (& rooted.Directory)]
  [name : (& str)]
  [expect-utf8 : bool]
  [expect-long : bool]) : bool
  (let
    [before : i64 (reopen-syscalls)]
    (with
      ([dir
          (rooted.reopen-directory parent name rooted.never-cancelled)
          rooted.drop-directory])
      (let
        [status : rooted.Status (rooted.directory-status (& dir))]
        (and
          (= (reopen-syscalls) before)
          (closed? status.close)
          (match status.operation
            [(InvalidUtf8 offset) (and expect-utf8 (= offset 1))]
            [(NameTooLong) expect-long]
            [(InvalidComponent) (and (not expect-utf8) (not expect-long))]
            [_ false]))))))

(define (reopen-directory-tests [root : (& rooted.Directory)]) : i64
  (let
    [nul-buf : byte_buf.ByteBuf
      (byte_buf.push
        (byte_buf.push (byte_buf.new) (cast 97 : u8))
        (cast 0 : u8))]
    [nul-name : String (byte_buf.to-string nul-buf)]
    [bad-utf8-buf : byte_buf.ByteBuf
      (byte_buf.push
        (byte_buf.push (byte_buf.new) (cast 65 : u8))
        (cast 255 : u8))]
    [bad-utf8 : String (byte_buf.to-string bad-utf8-buf)]
    [bs-buf : byte_buf.ByteBuf
      (byte_buf.push
        (byte_buf.push
          (byte_buf.push (byte_buf.new) (cast 97 : u8))
          (cast 92 : u8))
        (cast 98 : u8))]
    [bs-name : String (byte_buf.to-string bs-buf)]
    [long-buf : byte_buf.ByteBuf (byte_buf.with-capacity 256)]
    [i : i64 0]
    (while (< i 256)
      (set! long-buf (byte_buf.push long-buf (cast 65 : u8)))
      (+= i 1))
    (let
      [long-name : String (byte_buf.to-string long-buf)]
      ;; (a) Validation rejects before platform access (0 syscalls on Linux).
      (unless (reopen-invalid? root "" false false) (return 201))
      (unless (reopen-invalid? root "." false false) (return 202))
      (unless (reopen-invalid? root ".." false false) (return 203))
      (unless (reopen-invalid? root "a/b" false false) (return 204))
      (unless (reopen-invalid? root (& nul-name) false false) (return 205))
      (unless (reopen-invalid? root (& bad-utf8) true false) (return 206))
      (unless (reopen-invalid? root (& long-name) false true) (return 207))
      (cfg
        windows
        (begin
          (unless (reopen-invalid? root (& bs-name) false false) (return 208))
          (unless (reopen-invalid? root "a:b" false false) (return 209)))))
    ;; Closed parent and pre-open cancel reject with 0 syscalls on Linux.
    (with
      ([case-dir
          (rooted.create-directory root "reopen-case" rooted.never-cancelled)
          rooted.drop-directory])
      (unless
        (rooted.ok? (rooted.directory-status (& case-dir)).operation)
        (return 210))
      (let
        [before : i64 (reopen-syscalls)]
        (with
          ([cancelled
              (rooted.reopen-directory root "reopen-case" cancel)
              rooted.drop-directory])
          (let
            [status : rooted.Status (rooted.directory-status (& cancelled))]
            (unless
              (and
                (= (reopen-syscalls) before)
                (match status.operation
                  [(Cancelled) true]
                  [_ false])
                (closed? status.close))
              (return 211)))))
      ;; (b) Post-open cancel and independent operation/close failures.
      (set! reopen-cancel-calls 0)
      (let
        [before-closes : i64 (close-count)]
        (with
          ([cancelled
              (rooted.reopen-directory root "reopen-case" cancel-after-open)
              rooted.drop-directory])
          (let
            [status : rooted.Status (rooted.directory-status (& cancelled))]
            (unless
              (and
                (= reopen-cancel-calls 2)
                (= (close-count) (+ before-closes 1))
                (match status.operation
                  [(Cancelled) true]
                  [_ false])
                (rooted.ok? status.close))
              (return 212)))))
      (set! reopen-cancel-calls 0)
      (cfg
        windows
        (native.inject! native.FlushAndClose)
        (native.linux-rooted-test-fail-on!
          native.fs-linux-rooted-syscall-kind-close
          (+ (close-count) 1)
          5))
      (with
        ([cancelled
            (rooted.reopen-directory root "reopen-case" cancel-after-open)
            rooted.drop-directory])
        (cfg windows (native.inject! native.Normal))
        (let
          [status : rooted.Status (rooted.directory-status (& cancelled))]
          (unless
            (and
              (match status.operation
                [(Cancelled) true]
                [_ false])
              (match status.close
                [(CloseFailure) true]
                [_ false]))
            (return 213))))
      ;; Metadata verification fault preserves IoFailure and independent close.
      (cfg
        windows
        (native.inject! native.Query)
        (native.linux-rooted-test-fail-on!
          native.fs-linux-rooted-syscall-kind-fstat
          (+
            (native.linux-rooted-test-call-count
              native.fs-linux-rooted-syscall-kind-fstat)
            1)
          5))
      (with
        ([faulted
            (rooted.reopen-directory root "reopen-case" rooted.never-cancelled)
            rooted.drop-directory])
        (cfg windows (native.inject! native.Normal))
        (let
          [status : rooted.Status (rooted.directory-status (& faulted))]
          (unless
            (and
              (match status.operation
                [(IoFailure) true]
                [_ false])
              (rooted.ok? status.close))
            (return 214))))
      (cfg
        linux
        (begin
          (fail-next! native.fs-linux-rooted-syscall-kind-fstat 5)
          (native.linux-rooted-test-also-fail-on!
            native.fs-linux-rooted-syscall-kind-close
            (+ (close-count) 1)
            5)
          (with
            ([faulted
                (rooted.reopen-directory
                  root
                  "reopen-case"
                  rooted.never-cancelled)
                rooted.drop-directory])
            (native.linux-rooted-test-also-fail-on! -1 0 0)
            (let
              [status : rooted.Status (rooted.directory-status (& faulted))]
              (unless
                (and
                  (match status.operation
                    [(IoFailure) true]
                    [_ false])
                  (match status.close
                    [(CloseFailure) true]
                    [_ false]))
                (return 215))))))
      ;; Linux literal backslash opens only the literal child, never a/b.
      (cfg
        linux
        (begin
          (with
            ([lit
                (rooted.create-directory
                  (& case-dir)
                  (& bs-name)
                  rooted.never-cancelled)
                rooted.drop-directory])
            (unless
              (and
                (rooted.ok? (rooted.directory-status (& lit)).operation)
                (write-named-file! (& lit) "literal-marker" "lit")
                (rooted.ok? (rooted.close-directory! (&mut lit))))
              (return 216)))
          (with
            ([dir-a
                (rooted.create-directory
                  (& case-dir)
                  "a"
                  rooted.never-cancelled)
                rooted.drop-directory])
            (unless
              (rooted.ok? (rooted.directory-status (& dir-a)).operation)
              (return 217))
            (with
              ([dir-b
                  (rooted.create-directory (& dir-a) "b" rooted.never-cancelled)
                  rooted.drop-directory])
              (unless
                (and
                  (rooted.ok? (rooted.directory-status (& dir-b)).operation)
                  (write-named-file! (& dir-b) "traversal-marker" "bad")
                  (rooted.ok? (rooted.close-directory! (&mut dir-b))))
                (return 218)))
            (unless
              (rooted.ok? (rooted.close-directory! (&mut dir-a)))
              (return 219)))
          (with
            ([reopened
                (rooted.reopen-directory
                  (& case-dir)
                  (& bs-name)
                  rooted.never-cancelled)
                rooted.drop-directory])
            (unless
              (and
                (rooted.ok? (rooted.directory-status (& reopened)).operation)
                (read-component-matches? (& reopened) "literal-marker" "lit"))
              (return 220))
            (with
              ([missing
                  (rooted.open-reader
                    (& reopened)
                    "traversal-marker"
                    rooted.continue-read)
                  rooted.drop-reader])
              (unless
                (match (rooted.reader-status (& missing)).operation
                  [(NotFound) true]
                  [_ false])
                (return 221)))
            (unless
              (rooted.ok? (rooted.close-directory! (&mut reopened)))
              (return 222)))))
      ;; (c) Outcome classification: NotFound, WrongKind, UnsafeResolution, EXDEV.
      (unless (write-named-file! (& case-dir) "plain-file" "x") (return 223))
      (with
        ([missing
            (rooted.reopen-directory
              (& case-dir)
              "does-not-exist"
              rooted.never-cancelled)
            rooted.drop-directory])
        (let
          [status : rooted.Status (rooted.directory-status (& missing))]
          (unless
            (and
              (match status.operation
                [(NotFound) true]
                [_ false])
              (closed? status.close))
            (return 224))))
      (with
        ([wrong
            (rooted.reopen-directory
              (& case-dir)
              "plain-file"
              rooted.never-cancelled)
            rooted.drop-directory])
        (let
          [status : rooted.Status (rooted.directory-status (& wrong))]
          (unless
            (and
              (match status.operation
                [(WrongKind) true]
                [_ false])
              (closed? status.close))
            (return 225))))
      (cfg
        linux
        (with
          ([fifo
              (rooted.reopen-directory
                root
                "reopen-fifo"
                rooted.never-cancelled)
              rooted.drop-directory])
          (let
            [status : rooted.Status (rooted.directory-status (& fifo))]
            (unless
              (and
                (match status.operation
                  [(WrongKind) true]
                  [_ false])
                (closed? status.close))
              (return 226)))))
      ;; On Linux, openat2 with O_DIRECTORY | O_NOFOLLOW reports ENOTDIR
      ;; (WrongKind) for a final-component symlink (ELOOP/EXDEV/EAGAIN map to
      ;; UnsafeResolution below). Windows reports UnsafeResolution for a junction.
      (with
        ([sym
            (rooted.reopen-directory
              root
              "reopen-symlink"
              rooted.never-cancelled)
            rooted.drop-directory])
        (let
          [status : rooted.Status (rooted.directory-status (& sym))]
          (unless
            (and
              (cfg
                windows
                (match status.operation
                  [(UnsafeResolution) true]
                  [_ false])
                (match status.operation
                  [(WrongKind) true]
                  [_ false]))
              (match status.close
                [(or (Ok) (Closed)) true]
                [_ false]))
            (return 227))))
      (cfg
        linux
        (begin
          (let
            [codes : (Array i64 3) (array 11 18 40)]
            (for [item (& codes)]
              (fail-next!
                native.fs-linux-rooted-syscall-kind-reopen-directory
                (deref item))
              (with
                ([d
                    (rooted.reopen-directory
                      root
                      "reopen-case"
                      rooted.never-cancelled)
                    rooted.drop-directory])
                (let
                  [status : rooted.Status (rooted.directory-status (& d))]
                  (unless
                    (and
                      (match status.operation
                        [(UnsafeResolution) true]
                        [_ false])
                      (closed? status.close))
                    (return 228))))))
          ;; Publication rename EXDEV maps to CrossDevice, distinct from reopen EXDEV.
          (let
            [rb : rooted.Outcome rooted.Closed]
            (with
              ([stage
                  (rooted.create-population-directory
                    (& case-dir)
                    "xdev-stage"
                    (&mut rb)
                    rooted.never-cancelled)
                  rooted.drop-directory])
              (unless
                (rooted.ok? (rooted.directory-status (& stage)).operation)
                (return 229))
              (fail-next! native.fs-linux-rooted-syscall-kind-renameat2 18)
              (let
                [pub : rooted.Mutation
                  (rooted.publish-directory!
                    (& case-dir)
                    "xdev-stage"
                    (&mut stage)
                    (& case-dir)
                    "xdev-dest"
                    rooted.never-cancelled)]
                (unless
                  (and
                    (match pub.operation
                      [(CrossDevice) true]
                      [_ false])
                    (absent? "reopen-case/xdev-dest"))
                  (return 230)))
              (unless
                (rooted.ok? (rooted.close-directory! (&mut stage)))
                (return 231))))))
      ;; Close case-dir and test closed-parent reopen (0 syscalls on Linux).
      (unless
        (rooted.ok? (rooted.close-directory! (&mut case-dir)))
        (return 232))
      (let
        [before : i64 (reopen-syscalls)]
        (with
          ([closed-child
              (rooted.reopen-directory
                (& case-dir)
                "plain-file"
                rooted.never-cancelled)
              rooted.drop-directory])
          (let
            [status : rooted.Status (rooted.directory-status (& closed-child))]
            (unless
              (and
                (= (reopen-syscalls) before)
                (closed? status.operation)
                (closed? status.close))
              (return 233))))))
    ;; (d) Authority preservation across child (and Linux parent) rename/replacement.
    (with
      ([auth
          (rooted.create-directory root "reopen-auth" rooted.never-cancelled)
          rooted.drop-directory])
      (unless
        (rooted.ok? (rooted.directory-status (& auth)).operation)
        (return 234))
      (with
        ([gen
            (rooted.create-directory (& auth) "gen" rooted.never-cancelled)
            rooted.drop-directory])
        (unless
          (and
            (rooted.ok? (rooted.directory-status (& gen)).operation)
            (write-named-file! (& gen) "payload" "original-gen")
            (rooted.ok? (rooted.close-directory! (&mut gen))))
          (return 235)))
      (with
        ([held
            (rooted.reopen-directory (& auth) "gen" rooted.never-cancelled)
            rooted.drop-directory])
        (unless
          (rooted.ok? (rooted.directory-status (& held)).operation)
          (return 236))
        (when
          (!= (fs.rename-status "reopen-auth/gen" "reopen-auth/gen-moved") 0)
          (return 237))
        (with
          ([repl
              (rooted.create-directory (& auth) "gen" rooted.never-cancelled)
              rooted.drop-directory])
          (unless
            (and
              (rooted.ok? (rooted.directory-status (& repl)).operation)
              (write-named-file! (& repl) "payload" "replacement-gen")
              (rooted.ok? (rooted.close-directory! (&mut repl))))
            (return 238)))
        (cfg
          linux
          (when
            (!= (fs.rename-status "reopen-auth" "reopen-auth-moved") 0)
            (return 239)))
        (unless
          (read-component-matches? (& held) "payload" "original-gen")
          (return 240))
        (with
          ([reopened-repl
              (rooted.reopen-directory (& auth) "gen" rooted.never-cancelled)
              rooted.drop-directory])
          (unless
            (and
              (rooted.ok? (rooted.directory-status (& reopened-repl)).operation)
              (read-component-matches?
                (& reopened-repl)
                "payload"
                "replacement-gen")
              (rooted.ok? (rooted.close-directory! (&mut reopened-repl))))
            (return 241)))
        (unless (rooted.ok? (rooted.close-directory! (&mut held))) (return 242)))
      (unless (rooted.ok? (rooted.close-directory! (&mut auth))) (return 243)))
    ;; (e) Generation-read replay proof and no-replace collision winner check.
    (let
      [rb1 : rooted.Outcome rooted.Closed]
      (with
        ([stage1
            (rooted.create-population-directory
              root
              "gen-stage-1"
              (&mut rb1)
              rooted.never-cancelled)
            rooted.drop-directory])
        (unless
          (and
            (rooted.ok? (rooted.directory-status (& stage1)).operation)
            (write-named-file! (& stage1) "manifest" "winner-bytes"))
          (return 244))
        (let
          [pub1 : rooted.Mutation
            (rooted.publish-directory!
              root
              "gen-stage-1"
              (&mut stage1)
              root
              "gen-live"
              rooted.never-cancelled)]
          (unless
            (and
              (rooted.ok? pub1.operation)
              (rooted.ok? pub1.close)
              (rooted.ok? (rooted.close-directory! (&mut stage1))))
            (return 245)))))
    ;; Later reader reopens the published generation without the creator handle.
    (with
      ([reader-dir
          (rooted.reopen-directory root "gen-live" rooted.never-cancelled)
          rooted.drop-directory])
      (unless
        (and
          (rooted.ok? (rooted.directory-status (& reader-dir)).operation)
          (read-component-matches? (& reader-dir) "manifest" "winner-bytes")
          (rooted.ok? (rooted.close-directory! (&mut reader-dir))))
        (return 246)))
    ;; Same-name no-replace collision keeps the original winner.
    (let
      [rb2 : rooted.Outcome rooted.Closed]
      (with
        ([stage2
            (rooted.create-population-directory
              root
              "gen-stage-2"
              (&mut rb2)
              rooted.never-cancelled)
            rooted.drop-directory])
        (unless
          (and
            (rooted.ok? (rooted.directory-status (& stage2)).operation)
            (write-named-file! (& stage2) "manifest" "loser-bytes"))
          (return 247))
        (let
          [pub2 : rooted.Mutation
            (rooted.publish-directory!
              root
              "gen-stage-2"
              (&mut stage2)
              root
              "gen-live"
              rooted.never-cancelled)]
          (unless
            (and
              (match pub2.operation
                [(AlreadyExists) true]
                [_ false])
              (rooted.ok? (rooted.close-directory! (&mut stage2))))
            (return 248)))))
    (with
      ([winner
          (rooted.reopen-directory root "gen-live" rooted.never-cancelled)
          rooted.drop-directory])
      (unless
        (and
          (rooted.ok? (rooted.directory-status (& winner)).operation)
          (read-component-matches? (& winner) "manifest" "winner-bytes")
          (rooted.ok? (rooted.close-directory! (&mut winner))))
        (return 249)))
    0))

(define (replace-and-flush-tests [root : (& rooted.Directory)]) : i64
  (with
    ([work
        (rooted.create-directory root "cutover-parity" rooted.never-cancelled)
        rooted.drop-directory])
    (unless
      (rooted.ok? (rooted.directory-status (& work)).operation)
      (return 250))
    ;; Invalid names and pre-rename cancellation must not mutate anything.
    (let
      [before : i64 (close-count)]
      [bad-src : rooted.Mutation
        (rooted.replace-entry!
          (& work)
          "bad/src"
          (& work)
          "target"
          rooted.never-cancelled)]
      [bad-dst : rooted.Mutation
        (rooted.replace-entry!
          (& work)
          "src"
          (& work)
          (cfg windows "bad:dst" "bad/dst")
          rooted.never-cancelled)]
      [dot-dst : rooted.Mutation
        (rooted.replace-entry!
          (& work)
          "src"
          (& work)
          ".."
          rooted.never-cancelled)]
      (unless
        (and
          (match bad-src.operation
            [(InvalidComponent) true]
            [_ false])
          (closed? bad-src.close)
          (match bad-dst.operation
            [(InvalidComponent) true]
            [_ false])
          (closed? bad-dst.close)
          (match dot-dst.operation
            [(InvalidComponent) true]
            [_ false])
          (closed? dot-dst.close)
          (= (close-count) before))
        (return 251)))
    ;; Closed handle checks for replace-entry! and directory-flush!.
    (with
      ([closed-dir
          (rooted.create-directory (& work) "closed-sub" rooted.never-cancelled)
          rooted.drop-directory])
      (unless
        (and
          (rooted.ok? (rooted.directory-status (& closed-dir)).operation)
          (rooted.ok? (rooted.close-directory! (&mut closed-dir))))
        (return 252))
      (let
        [r1 : rooted.Mutation
          (rooted.replace-entry!
            (& closed-dir)
            "a"
            (& work)
            "b"
            rooted.never-cancelled)]
        [r2 : rooted.Mutation
          (rooted.replace-entry!
            (& work)
            "a"
            (& closed-dir)
            "b"
            rooted.never-cancelled)]
        [f1 : rooted.Outcome
          (rooted.directory-flush! (& closed-dir) rooted.never-cancelled)]
        (unless
          (and (closed? r1.operation) (closed? r2.operation) (closed? f1))
          (return 253))))
    (unless
      (rooted.ok?
        (rooted.remove-empty-directory!
          (& work)
          "closed-sub"
          rooted.never-cancelled).operation)
      (return 254))
    ;; directory-flush! contract: Linux Ok/Cancelled, Windows Unsupported/Cancelled.
    (let
      [fl-cancel : rooted.Outcome (rooted.directory-flush! (& work) cancel)]
      [fl-live : rooted.Outcome
        (rooted.directory-flush! (& work) rooted.never-cancelled)]
      (unless
        (and
          (match fl-cancel
            [(Cancelled) true]
            [_ false])
          (cfg
            windows
            (match fl-live
              [(Unsupported) true]
              [_ false])
            (rooted.ok? fl-live)))
        (return 255)))
    ;; Stage v1, hold verified Reader across replace-entry!, verify same physical ID.
    (with
      ([stage1
          (rooted.create-directory (& work) "stage1" rooted.never-cancelled)
          rooted.drop-directory])
      (unless
        (and
          (rooted.ok? (rooted.directory-status (& stage1)).operation)
          (write-named-file! (& stage1) "primary" "payload-v1"))
        (return 256))
      ;; Pre-rename cancel leaves source in place and target absent.
      (let
        [cancelled : rooted.Mutation
          (rooted.replace-entry! (& stage1) "primary" (& work) "target" cancel)]
        (unless
          (and
            (match cancelled.operation
              [(Cancelled) true]
              [_ false])
            (closed? cancelled.close))
          (return 257)))
      (with
        ([held
            (rooted.open-reader (& stage1) "primary" rooted.continue-read)
            rooted.drop-reader])
        (let
          [snap-before : rooted.ReaderSnapshot
            (rooted.reader-snapshot (& held) rooted.continue-read)]
          (unless
            (and
              (rooted.ok? (rooted.reader-status (& held)).operation)
              (rooted.ok? snap-before.result)
              (= snap-before.length 10))
            (return 258))
          (let
            [cut : rooted.Mutation
              (rooted.replace-entry!
                (& stage1)
                "primary"
                (& work)
                "target"
                rooted.never-cancelled)]
            (unless
              (and
                (rooted.ok? cut.operation)
                (match cut.close
                  [(or (Ok) (Closed)) true]
                  [_ false]))
              (return 259)))
          (let
            [snap-after : rooted.ReaderSnapshot
              (rooted.reader-snapshot (& held) rooted.continue-read)]
            (unless
              (and
                (rooted.ok? snap-after.result)
                (rooted.same-file-identity? (& snap-before) (& snap-after)))
              (return 260)))
          (with
            ([cur
                (rooted.open-reader (& work) "target" rooted.continue-read)
                rooted.drop-reader])
            (let
              [snap-cur : rooted.ReaderSnapshot
                (rooted.reader-snapshot (& cur) rooted.continue-read)]
              (unless
                (and
                  (rooted.ok? (rooted.reader-status (& cur)).operation)
                  (rooted.ok? snap-cur.result)
                  (rooted.same-file-identity? (& snap-before) (& snap-cur))
                  (read-component-matches? (& work) "target" "payload-v1")
                  (rooted.ok? (rooted.close-reader! (&mut cur))))
                (return 261))))
          (unless (rooted.ok? (rooted.close-reader! (&mut held))) (return 262))))
      (unless (rooted.ok? (rooted.close-directory! (&mut stage1))) (return 263)))
    (unless
      (rooted.ok?
        (rooted.remove-empty-directory!
          (& work)
          "stage1"
          rooted.never-cancelled).operation)
      (return 264))
    ;; Replace existing target while old reader is open; verify both readers.
    (with
      ([old-reader
          (rooted.open-reader (& work) "target" rooted.continue-read)
          rooted.drop-reader]
        [stage2
          (rooted.create-directory (& work) "stage2" rooted.never-cancelled)
          rooted.drop-directory])
      (unless
        (and
          (rooted.ok? (rooted.reader-status (& old-reader)).operation)
          (rooted.ok? (rooted.directory-status (& stage2)).operation)
          (write-named-file! (& stage2) "primary" "payload-v2-newer"))
        (return 265))
      (with
        ([new-reader
            (rooted.open-reader (& stage2) "primary" rooted.continue-read)
            rooted.drop-reader])
        (let
          [snap-new : rooted.ReaderSnapshot
            (rooted.reader-snapshot (& new-reader) rooted.continue-read)]
          (unless
            (and
              (rooted.ok? (rooted.reader-status (& new-reader)).operation)
              (rooted.ok? snap-new.result))
            (return 266))
          (let
            [cut2 : rooted.Mutation
              (rooted.replace-entry!
                (& stage2)
                "primary"
                (& work)
                "target"
                rooted.never-cancelled)]
            (unless
              (and
                (rooted.ok? cut2.operation)
                (match cut2.close
                  [(or (Ok) (Closed)) true]
                  [_ false]))
              (return 267)))
          ;; Verify old-reader still reads v1 and current name is v2 with snap-new identity.
          (let
            [buf : byte_buf.ByteBuf (byte_buf.from-string "................")]
            (match (rooted.read-into!
              (&mut old-reader)
              (byte_buf.as-mut-bytes (&mut buf))
              16
              rooted.continue-read)
              [(Ok n)
                (let
                  [got : String
                    (string.substring (& (byte_buf.to-string buf)) 0 n)]
                  (unless (string.eq (& got) "payload-v1") (return 268)))]
              [_ (return 268)]))
          (with
            ([cur2
                (rooted.open-reader (& work) "target" rooted.continue-read)
                rooted.drop-reader])
            (let
              [snap-cur2 : rooted.ReaderSnapshot
                (rooted.reader-snapshot (& cur2) rooted.continue-read)]
              (unless
                (and
                  (rooted.ok? (rooted.reader-status (& cur2)).operation)
                  (rooted.same-file-identity? (& snap-new) (& snap-cur2))
                  (read-component-matches? (& work) "target" "payload-v2-newer")
                  (rooted.ok? (rooted.close-reader! (&mut cur2))))
                (return 269))))
          (unless
            (rooted.ok? (rooted.close-reader! (&mut new-reader)))
            (return 270))))
      (unless
        (and
          (rooted.ok? (rooted.close-reader! (&mut old-reader)))
          (rooted.ok? (rooted.close-directory! (&mut stage2))))
        (return 271)))
    (unless
      (rooted.ok?
        (rooted.remove-empty-directory!
          (& work)
          "stage2"
          rooted.never-cancelled).operation)
      (return 272))
    ;; Target-specific fault injection: Linux EXDEV + dir fsync failure;
    ;; Windows RenameFailure + FlushAndClose (operation Ok with CloseFailure).
    (cfg
      windows
      (begin
        (unless (write-named-file! (& work) "fault-src" "fault") (return 273))
        (native.inject! native.RenameFailure)
        (let
          [rf : rooted.Mutation
            (rooted.replace-entry!
              (& work)
              "fault-src"
              (& work)
              "target"
              rooted.never-cancelled)]
          (native.inject! native.Normal)
          (unless
            (and
              (match rf.operation
                [(IoFailure) true]
                [_ false])
              (rooted.ok? rf.close))
            (return 274)))
        (native.inject! native.FlushAndClose)
        (let
          [fc : rooted.Mutation
            (rooted.replace-entry!
              (& work)
              "fault-src"
              (& work)
              "target"
              rooted.never-cancelled)]
          (native.inject! native.Normal)
          (unless
            (and
              (rooted.ok? fc.operation)
              (match fc.close
                [(CloseFailure) true]
                [_ false]))
            (return 275))))
      (begin
        (unless (write-named-file! (& work) "fault-src" "fault") (return 273))
        (fail-next! native.fs-linux-rooted-syscall-kind-renameat 18)
        (let
          [exdev : rooted.Mutation
            (rooted.replace-entry!
              (& work)
              "fault-src"
              (& work)
              "target"
              rooted.never-cancelled)]
          (unless
            (match exdev.operation
              [(CrossDevice) true]
              [_ false])
            (return 274)))
        (fail-next! native.fs-linux-rooted-syscall-kind-directory-fsync 5)
        (let
          [fl-err : rooted.Outcome
            (rooted.directory-flush! (& work) rooted.never-cancelled)]
          (unless
            (match fl-err
              [(FlushFailure) true]
              [_ false])
            (return 275)))
        (unless
          (rooted.ok?
            (rooted.unlink-entry! (& work) "fault-src" rooted.never-cancelled).operation)
          (return 276))))
    (unless (rooted.ok? (rooted.close-directory! (&mut work))) (return 277)))
  0)

;; Portable no-replace entry publication: fresh move, AlreadyExists collision
;; preserving both source and existing target, invalid names, closed dirs,
;; pre-rename cancel, and target-specific fault injection.
(define (publish-entry-tests [parent : (& rooted.Directory)]) : i64
  (with
    ([work
        (rooted.create-directory parent "publish-entry" rooted.never-cancelled)
        rooted.drop-directory])
    (unless
      (rooted.ok? (rooted.directory-status (& work)).operation)
      (return 278))
    ;; Invalid component names rejected before OS call.
    (let
      [bad1 : rooted.Mutation
        (rooted.publish-entry!
          (& work)
          "a/b"
          (& work)
          "ok"
          rooted.never-cancelled)]
      [bad2 : rooted.Mutation
        (rooted.publish-entry!
          (& work)
          "ok"
          (& work)
          ".."
          rooted.never-cancelled)]
      (unless
        (and
          (match bad1.operation
            [(InvalidComponent) true]
            [_ false])
          (match bad2.operation
            [(InvalidComponent) true]
            [_ false]))
        (return 279)))
    ;; Closed directory returns Closed.
    (with
      ([closed-dir
          (rooted.create-directory (& work) "closed-pe" rooted.never-cancelled)
          rooted.drop-directory])
      (unless
        (and
          (rooted.ok? (rooted.directory-status (& closed-dir)).operation)
          (rooted.ok? (rooted.close-directory! (&mut closed-dir))))
        (return 280))
      (let
        [r1 : rooted.Mutation
          (rooted.publish-entry!
            (& closed-dir)
            "a"
            (& work)
            "b"
            rooted.never-cancelled)]
        [r2 : rooted.Mutation
          (rooted.publish-entry!
            (& work)
            "a"
            (& closed-dir)
            "b"
            rooted.never-cancelled)]
        (unless
          (and (closed? r1.operation) (closed? r2.operation))
          (return 281))))
    (unless
      (rooted.ok?
        (rooted.remove-empty-directory!
          (& work)
          "closed-pe"
          rooted.never-cancelled).operation)
      (return 282))
    ;; Stage file, test cancel, fresh no-replace publish, and collision.
    (with
      ([stage1
          (rooted.create-directory (& work) "pe-stage1" rooted.never-cancelled)
          rooted.drop-directory])
      (unless
        (and
          (rooted.ok? (rooted.directory-status (& stage1)).operation)
          (write-named-file! (& stage1) "item" "support-v1"))
        (return 283))
      (let
        [cancelled : rooted.Mutation
          (rooted.publish-entry! (& stage1) "item" (& work) "imm-v1" cancel)]
        (unless
          (and
            (match cancelled.operation
              [(Cancelled) true]
              [_ false])
            (closed? cancelled.close))
          (return 284)))
      (let
        [pub1 : rooted.Mutation
          (rooted.publish-entry!
            (& stage1)
            "item"
            (& work)
            "imm-v1"
            rooted.never-cancelled)]
        (unless
          (and
            (rooted.ok? pub1.operation)
            (match pub1.close
              [(or (Ok) (Closed)) true]
              [_ false])
            (read-component-matches? (& work) "imm-v1" "support-v1"))
          (return 285)))
      ;; Second file targeting the same immutable name collides with AlreadyExists.
      (unless (write-named-file! (& stage1) "item2" "support-v2") (return 286))
      (let
        [col : rooted.Mutation
          (rooted.publish-entry!
            (& stage1)
            "item2"
            (& work)
            "imm-v1"
            rooted.never-cancelled)]
        (unless
          (and
            (match col.operation
              [(AlreadyExists) true]
              [_ false])
            (match col.close
              [(or (Ok) (Closed)) true]
              [_ false])
            (read-component-matches? (& work) "imm-v1" "support-v1")
            (read-component-matches? (& stage1) "item2" "support-v2"))
          (return 287)))
      (unless
        (rooted.ok?
          (rooted.unlink-entry! (& stage1) "item2" rooted.never-cancelled).operation)
        (return 288))
      (unless (rooted.ok? (rooted.close-directory! (&mut stage1))) (return 289)))
    (unless
      (rooted.ok?
        (rooted.remove-empty-directory!
          (& work)
          "pe-stage1"
          rooted.never-cancelled).operation)
      (return 290))
    ;; Target-specific fault injection.
    (cfg
      windows
      (begin
        (unless (write-named-file! (& work) "pe-fault" "pf") (return 291))
        (native.inject! native.RenameFailure)
        (let
          [rf : rooted.Mutation
            (rooted.publish-entry!
              (& work)
              "pe-fault"
              (& work)
              "imm-v2"
              rooted.never-cancelled)]
          (native.inject! native.Normal)
          (unless
            (and
              (match rf.operation
                [(IoFailure) true]
                [_ false])
              (rooted.ok? rf.close))
            (return 292)))
        (native.inject! native.FlushAndClose)
        (let
          [fc : rooted.Mutation
            (rooted.publish-entry!
              (& work)
              "pe-fault"
              (& work)
              "imm-v2"
              rooted.never-cancelled)]
          (native.inject! native.Normal)
          (unless
            (and
              (rooted.ok? fc.operation)
              (match fc.close
                [(CloseFailure) true]
                [_ false]))
            (return 293))))
      (begin
        (unless (write-named-file! (& work) "pe-fault" "pf") (return 291))
        (fail-next! native.fs-linux-rooted-syscall-kind-renameat2 18)
        (let
          [exdev : rooted.Mutation
            (rooted.publish-entry!
              (& work)
              "pe-fault"
              (& work)
              "imm-v2"
              rooted.never-cancelled)]
          (unless
            (match exdev.operation
              [(CrossDevice) true]
              [_ false])
            (return 292)))
        (fail-next! native.fs-linux-rooted-syscall-kind-renameat2 38)
        (let
          [unsup : rooted.Mutation
            (rooted.publish-entry!
              (& work)
              "pe-fault"
              (& work)
              "imm-v2"
              rooted.never-cancelled)]
          (unless
            (match unsup.operation
              [(Unsupported) true]
              [_ false])
            (return 293)))
        (unless
          (rooted.ok?
            (rooted.unlink-entry! (& work) "pe-fault" rooted.never-cancelled).operation)
          (return 294))))
    (unless (rooted.ok? (rooted.close-directory! (&mut work))) (return 295)))
  0)

(define (main) : i64
  (with
    ([root (rooted.open-root "." rooted.never-cancelled) rooted.drop-directory])
    (unless
      (rooted.ok? (rooted.directory-status (& root)).operation)
      (return 1))
    (if (string.eq (io.arg 1) "file")
      (with
        ([file
            (rooted.create-file (& root) "claim" rooted.never-cancelled)
            rooted.drop-file])
        (match (rooted.file-status (& file)).operation
          [(AlreadyExists) 43]
          [(Ok)
            (let
              [r : rooted.Finished
                (write-file (&mut file) 7 false rooted.never-cancelled)]
              (if (rooted.finished? r)
                42
                7))]
          [_ 2]))
      (with
        ([child
            (rooted.create-directory (& root) "claim" rooted.never-cancelled)
            rooted.drop-directory])
        (match (rooted.directory-status (& child)).operation
          [(AlreadyExists) 43]
          [(Ok)
            (let
              [code : i64
                (with
                  ([nested
                      (rooted.create-directory
                        (& child)
                        "child"
                        rooted.never-cancelled)
                      rooted.drop-directory])
                  (unless
                    (rooted.ok? (rooted.directory-status (& nested)).operation)
                    (return 9))
                  (materialize (& child) (& nested)))]
              (unless (= code 0) (return code))
              (let
                [population-code : i64 (population-tests (& root))]
                (unless (= population-code 0) (return population-code)))
              (let
                [reopen-code : i64 (reopen-directory-tests (& root))]
                (unless (= reopen-code 0) (return reopen-code)))
              (let
                [cutover-code : i64 (replace-and-flush-tests (& root))]
                (unless (= cutover-code 0) (return cutover-code)))
              (let
                [pub-entry-code : i64 (publish-entry-tests (& root))]
                (unless (= pub-entry-code 0) (return pub-entry-code)))
              (if (and
                (rooted.ok? (rooted.publication-volume (& child)))
                (rooted.ok? (rooted.close-directory! (&mut child)))
                (closed? (rooted.publication-volume (& child)))
                (closed? (rooted.close-directory! (&mut child))))
                42
                8))]
          [_ 2])))))