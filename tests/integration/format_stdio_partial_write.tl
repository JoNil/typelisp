;; A print whose write stops partway writes the rest once. A child prints one
;; line that its pipe cannot hold. While it is blocked the parent stops and
;; continues it, which makes the kernel return the bytes written so far. A print
;; whose write fails partway exits with status 134 and writes no more. Linux
;; only: the manifest row is, and every raw system call is behind `cfg`.
(cfg (not windows) (import stdlib.format))
(cfg (not windows) (import stdlib.io))
(import stdlib.string)

(define number-count : i64
  30000)

;: Build the text of the numbers from 100000 on, so every position is distinct.
(define (numbers) : String
  (let
    [bytes : (__tl_dyn-array u8) (__tl_make-array u8 (* 6 number-count))]
    [i : i64 0]
    (while (< i number-count)
      (let
        [digits : String (string.int->string (+ 100000 i))]
        [k : i64 0]
        (while (< k 6)
          (set!
            (array-ref bytes (+ (* 6 i) k))
            (cast (string.string-ref digits k) : u8))
          (set! k (+ k 1))))
      (set! i (+ i 1)))
    (unsafe
      (string-from-bytes
        (ptr-cast (__tl_array-data bytes) : (Ptr u8))
        (* 6 number-count)))))

(cfg
  (not windows)
  (define (word-address [words : (& (__tl_dyn-array i32))]) : i64
    (unsafe
      (cast (ptr->int (__tl_array-data (deref words))) : i64))))

;: Count the write calls of this process from the `syscw` line of its io file.
(cfg
  (not windows)
  (define (write-calls) : i64
    (let
      [path : String "/proc/self/io"]
      [name : (__tl_dyn-array u8) (io.c-string (& path))]
      [data : (__tl_dyn-array u8) (__tl_make-array u8 512)]
      [length : i64
        (unsafe
          (syscall
            0
            (syscall 2 (cast (ptr->int (__tl_array-data name)) : i64) 0 0)
            (cast (ptr->int (__tl_array-data data)) : i64)
            512))]
      [line : i64 0]
      [count : i64 0]
      [i : i64 0]
      (while (< i length)
        (let
          [byte : i64 (cast (array-ref data i) : i64)]
          (if (= byte 10)
            (set! line (+ line 1))
            (when
              (and (= line 3) (>= byte 48) (<= byte 57))
              (set! count (+ (* count 10) (- byte 48)))))
          (set! i (+ i 1))))
      count)))

;: Print the line in the child. Returns 42 if that took more than one write.
(cfg
  (not windows)
  (define (child [reader : i64] [writer : i64]) : i64
    (let
      [text : String (numbers)]
      (unsafe
        (syscall 33 writer 1)
        (syscall 3 writer)
        (syscall 3 reader))
      (let
        [before : i64 (write-calls)]
        (io.println "[{}|{}]" text 7)
        (if (> (write-calls) (+ before 1))
          42
          3)))))

;: Interrupt the blocked child and compare every byte it prints. Returns the
;: child's result, or an error.
(cfg
  (not windows)
  (define (parent [reader : i64] [writer : i64] [child-id : i64]) : i64
    (let
      [want : String (format.format "[{}|{}]\n" (numbers) 7)]
      [status : (__tl_dyn-array i32) (__tl_make-array i32 1)]
      [data : (__tl_dyn-array u8) (__tl_make-array u8 65536)]
      [seen : i64 0]
      [same? : bool true]
      [count : i64 1]
      (unsafe
        (syscall 3 writer)
        ;; Wait until FIONREAD reaches F_GETPIPE_SZ, so that the child is blocked.
        (while (< (cast (array-ref status 0) : i64) (syscall 72 reader 1032))
          (set! count (syscall 16 reader 0x541b (word-address (& status))))
          (set! count (syscall 24)))
        ;; SIGSTOP, wait for the stop (WUNTRACED), SIGCONT.
        (syscall 62 child-id 19)
        (syscall 61 child-id (word-address (& status)) 2 0)
        (syscall 62 child-id 18))
      (set! count 1)
      (while (> count 0)
        (set!
          count
          (unsafe
            (syscall
              0
              reader
              (cast (ptr->int (__tl_array-data data)) : i64)
              65536)))
        (let
          [i : i64 0]
          (while (< i count)
            (when
              (or
                (>= (+ seen i) (string.string-length (& want)))
                (!=
                  (cast (array-ref data i) : i64)
                  (cast (string.string-ref want (+ seen i)) : i64)))
              (set! same? false)
              (set! i count))
            (set! i (+ i 1))))
        (when (> count 0) (set! seen (+ seen count))))
      (unsafe
        (syscall 61 child-id (word-address (& status)) 0 0))
      (if (and same? (= seen (string.string-length (& want))))
        (bit-and (shr (cast (array-ref status 0) : i64) 8) 255)
        2))))

;: Print into a file that may hold 10 bytes. A write that reaches the limit is
;: cut short, and the next one fails (EFBIG). Returns only if the print does.
(cfg
  (not windows)
  (define (limited-child [file : i64] [literal? : bool]) : i64
    (let
      [ignore : (__tl_dyn-array i64) (__tl_make-array i64 4)]
      [limit : (__tl_dyn-array i64) (__tl_make-array i64 2)]
      (set! (array-ref ignore 0) 1)
      (set! (array-ref limit 0) 10)
      (set! (array-ref limit 1) 10)
      (unsafe
        ;; Ignore SIGXFSZ (25), so that the write returns; set RLIMIT_FSIZE.
        (syscall 13 25 (cast (ptr->int (__tl_array-data ignore)) : i64) 0 8)
        (syscall 160 1 (cast (ptr->int (__tl_array-data limit)) : i64))
        (syscall 33 file 1))
      (if literal?
        (io.println "0123456789abcdef")
        (io.println "0123{}{}" 456789 "abcdef"))
      3)))

;: True when the print exits with status 134 and leaves the first 10 bytes.
(cfg
  (not windows)
  (define (stops-at-error? [literal? : bool]) : bool
    (let
      [name : (__tl_dyn-array u8) (__tl_make-array u8 1)]
      [data : (__tl_dyn-array u8) (__tl_make-array u8 64)]
      [status : (__tl_dyn-array i32) (__tl_make-array i32 1)]
      ;; A memory file (memfd_create).
      [file : i64
        (unsafe
          (syscall 319 (cast (ptr->int (__tl_array-data name)) : i64) 0))]
      [child-id : i64
        (unsafe
          (syscall 57))]
      (when (= child-id 0) (io.platform-exit (limited-child file literal?)))
      (unsafe
        (syscall 61 child-id (word-address (& status)) 0 0))
      (and
        (= (cast (array-ref status 0) : i64) (* 134 256))
        (=
          (unsafe
            (syscall
              17
              file
              (cast (ptr->int (__tl_array-data data)) : i64)
              64
              0))
          10)
        (= (cast (array-ref data 0) : i64) 48)
        (= (cast (array-ref data 9) : i64) 57)))))

(define (main) : i64
  (cfg
    windows
    0
    (let
      [ends : (__tl_dyn-array i32) (__tl_make-array i32 2)]
      [_made : i64
        (unsafe
          (syscall 22 (word-address (& ends))))]
      [reader : i64 (cast (array-ref ends 0) : i64)]
      [writer : i64 (cast (array-ref ends 1) : i64)]
      [child-id : i64
        (unsafe
          (syscall 57))]
      (if (= child-id 0)
        (child reader writer)
        (if (and (stops-at-error? true) (stops-at-error? false))
          (parent reader writer child-id)
          4)))))