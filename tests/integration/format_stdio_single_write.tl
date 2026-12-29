;; Every stdio print call makes one write call, newline included, whatever its
;; output is made of. The kernel counts this process's write calls: `syscw` in
;; /proc/self/io on Linux, WriteOperationCount on Windows.
(import stdlib.format)
(import stdlib.io)
(import stdlib.string)

(defstruct Shown
  (value i64))

;; lint-allow: function-name-case -- exact nominal suffix is the protocol key.
(define (format-write-Shown
  [shown : (& Shown)]
  [formatter : (&mut format.Formatter)]) : unit
  (format.formatter-write-string! formatter "<")
  (format.formatter-write-string! formatter (string.int->string shown.value))
  (format.formatter-write-string! formatter ">"))

(defstruct Long
  (count i64))

;: Write past the inline print buffer from inside an arena of the hook.
;; lint-allow: function-name-case -- exact nominal suffix is the protocol key.
(define (format-write-Long
  [long : (& Long)]
  [formatter : (&mut format.Formatter)]) : unit
  (with-arena
    scratch
    (let
      [i : i64 0]
      (while (< i long.count)
        (format.formatter-write-string! formatter (string.int->string (% i 10)))
        (set! i (+ i 1))))))

(cfg
  windows
  (unsafe
    (extern (current-process) : i64 (:symbol "GetCurrentProcess"))))

(cfg
  windows
  (unsafe
    (extern (process-io-counters [process : i64] [counters : (MutPtr i64)]) : i32 (:symbol "GetProcessIoCounters"))))

;: Count the write calls this process has made, or return -1.
(define (write-calls) : i64
  (cfg
    windows
    (let
      [counters : (__tl_dyn-array i64) (__tl_make-array i64 6)]
      (if (=
        (unsafe
          (process-io-counters (current-process) (__tl_array-data counters)))
        (cast 0 : i32))
        -1
        (array-ref counters 1)))
    (let
      [path : String "/proc/self/io"]
      [name : (__tl_dyn-array u8) (io.c-string (& path))]
      [data : (__tl_dyn-array u8) (__tl_make-array u8 512)]
      [fd : i64
        (unsafe
          (syscall 2 (cast (ptr->int (__tl_array-data name)) : i64) 0 0))]
      [length : i64
        (unsafe
          (syscall 0 fd (cast (ptr->int (__tl_array-data data)) : i64) 512))]
      [_closed : i64
        (unsafe
          (syscall 3 fd))]
      [line : i64 0]
      [count : i64 0]
      [i : i64 0]
      (when (<= length 0) (return -1))
      ;; The fourth line is `syscw: <count>`.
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

(define calls : i64
  0)
(define checks : i64
  0)
(define failed : i64
  0)

;: Check for exactly one write call since the previous check.
(define (one!) : unit
  (set! checks (+ checks 1))
  (when (and (!= (write-calls) (+ calls 1)) (= failed 0)) (set! failed checks))
  (set! calls (write-calls)))

(define (print-all [i : i64] [text : (& text str)]) : unit
  (io.println "literal")
  (one!)
  (io.print "no end;")
  (one!)
  (io.eprintln "error literal")
  (one!)
  (io.println)
  (one!)
  (io.eprintln)
  (one!)
  (io.println "{}" i)
  (one!)
  (io.println "{}" text)
  (one!)
  (io.println "{}" true)
  (one!)
  (io.print "{}\n" 1.5)
  (one!)
  (io.println "item {} of {}" i 10)
  (one!)
  (io.eprintln "{:>4};{:<4};{i:x}" i text)
  (one!)
  (io.println "{:?} {:?}" i text)
  (one!)
  (io.println "{} and {}" (Shown i) i)
  (one!)
  (let
    ;; lint-allow: unused-variable -- used by the format capture.
    [shown : Shown (Shown 8)]
    [arguments (format.args "kept {} {shown}" i)]
    (io.println arguments)
    (one!)
    (io.println "[{arguments}]")
    (one!)))

(define (main) : i64
  (io.println "start")
  (set! calls (write-calls))
  (when (< calls 0) (return 99))
  (let
    [text : String (string.int->string 77)]
    (print-all 7 (& text)))
  (io.println "{}" (Long 600))
  (one!)
  (with-arena
    scratch
    (let
      [text (string.int->string 88)]
      (print-all 9 (& text))
      (io.println "{} {:?}" text text)
      (one!)))
  (if (= failed 0)
    42
    failed))