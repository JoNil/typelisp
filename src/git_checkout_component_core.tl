;# Host-scoped v1 admission of one native Git tree-entry name.
(import stdlib.byte_buf)
(import stdlib.format)
(import stdlib.git_checkout_unicode_key as unicode_key)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.string_utf8 as utf8)

(defstruct Limits
  (max-input-bytes i64)
  (max-utf16-units i64)
  (max-key-bytes i64)
  (windows? bool))

(define (v1-limits-for [windows? : bool]) : Limits
  (Limits 255 255 16384 windows?))

(define (v1-limits) : Limits
  (v1-limits-for (cfg windows true false)))

;: Owned storage in the caller's active arena. Accessors expose shared views.
(defstruct Component
  (original String (:opaque))
  (key String (:opaque))
  (original-size i64 (:opaque))
  (utf16-size i64 (:opaque))
  (key-size i64 (:opaque))
  (context String (:opaque)))

(defenum ComponentErrorKind
  (InvalidLimits)
  (Empty)
  (InputLimit)
  (ForbiddenScalar u32)
  (Utf16Limit)
  (UnicodeKey unicode_key.KeyErrorKind)
  (DotComponent)
  (TrailingSpaceOrDot)
  (DeviceName)
  (GitControlName))

(defstruct AdmissionError
  (kind ComponentErrorKind)
  (offset i64)
  (context String)
  (omitted-context-bytes i64))

(defenum Admission
  (:must-use)
  (Admitted Component)
  (Rejected AdmissionError))

(define (original [component : (& owner Component)]) : (& owner str)
  (& component.original))

(define (key [component : (& owner Component)]) : (& owner str)
  (& component.key))

(define (original-size [component : (& Component)]) : i64
  component.original-size)

(define (utf16-size [component : (& Component)]) : i64
  component.utf16-size)

(define (key-size [component : (& Component)]) : i64
  component.key-size)

(define (context [component : (& owner Component)]) : (& owner str)
  (& component.context))

(define (reject [text : (& str)] [kind : ComponentErrorKind] [offset : i64]) : Admission
  (let
    [size : i64 (string.string-length text)]
    [maximum : Limits (v1-limits)]
    [shown : i64
      (if (> size maximum.max-input-bytes)
        maximum.max-input-bytes
        size)]
    (Rejected
      (AdmissionError
        kind
        offset
        (if (= shown size)
          (format.format-debug-string-core text)
          (with-scratch
            (let
              [prefix : String (string.substring text 0 shown)]
              (format.format-debug-string-core (& prefix)))))
        (- size shown)))))

(define (within? [requested : i64] [maximum : i64]) : bool
  (and (>= requested 0) (<= requested maximum)))

(define (forbidden? [scalar : u32] [windows? : bool]) : bool
  (if windows?
    (match scalar
      [(or 34 42 47 58 60 62 63 92 124) true]
      [_ (< scalar 32)])
    (or (= scalar 0) (= scalar 47))))

(defenum ScanResult
  (:must-use)
  (Count i64)
  (Issue ComponentErrorKind i64))

;; Unicode key admission reports decoder errors. Stop this scan when there
;; is no further decoded scalar or when its first local candidate is known.
(define (scan [text : (& str)] [max-units : i64] [windows? : bool]) : ScanResult
  (let
    [offset : i64 0]
    [units : i64 0]
    (while (< offset (string.string-length text))
      (match (utf8.decode-at text offset)
        [(utf8.Scalar scalar next)
          (when
            (forbidden? scalar.value windows?)
            (return (Issue (ForbiddenScalar scalar.value) offset)))
          (let
            [width : i64
              (if (> scalar.value 0xffff)
                2
                1)]
            (when
              (and windows? (> width (- max-units units)))
              (return (Issue (Utf16Limit) offset)))
            (set! units (+ units width)))
          (set! offset next)]
        [_ (break)]))
    (Count units)))

(define (key-error-first?
  [failure : (& unicode_key.KeyError)]
  [local-offset : i64]) : bool
  (cond
    [(< failure.offset local-offset) true]
    [(> failure.offset local-offset) false]
    [else
      (match (& failure.kind)
        [(or (unicode_key.InvalidUtf8 _) (unicode_key.Noncharacter)
             (unicode_key.Unassigned))
          true]
        [_ false])]))

(define (ascii-fold [byte : u8]) : u8
  (if (and (>= byte 65) (<= byte 90))
    (+ byte 32)
    byte))

(define (ascii-fold-prefix-eq?
  [text : (& str)]
  [end : i64]
  [lowercase : (& str)]) : bool
  (let
    [size : i64 (string.string-length lowercase)]
    (and
      (= end size)
      (all? [index (iterator.range 0 size)]
        (=
          (ascii-fold (cast (string.string-ref text index) : u8))
          (cast (string.string-ref lowercase index) : u8))))))

(define (numbered-device? [text : (& str)] [end : i64]) : bool
  (and
    (or (= end 4) (= end 5))
    (or
      (ascii-fold-prefix-eq? text 3 "com")
      (ascii-fold-prefix-eq? text 3 "lpt"))
    (match (utf8.decode-at text 3)
      [(utf8.Scalar digit next)
        (and
          (= next end)
          (or
            (and (>= digit.value 49) (<= digit.value 57))
            (= digit.value 0xb9)
            (= digit.value 0xb2)
            (= digit.value 0xb3)))]
      [_ false])))

(define (device? [text : (& str)]) : bool
  (let
    [end : i64 0]
    [size : i64 (string.string-length text)]
    (while (and (< end size) (!= (cast (string.string-ref text end) : u8) 46))
      (+= end 1))
    (while (and (> end 0) (= (cast (string.string-ref text (- end 1)) : u8) 32))
      (-= end 1))
    (or
      (ascii-fold-prefix-eq? text end "con")
      (ascii-fold-prefix-eq? text end "prn")
      (ascii-fold-prefix-eq? text end "aux")
      (ascii-fold-prefix-eq? text end "nul")
      (ascii-fold-prefix-eq? text end "conin$")
      (ascii-fold-prefix-eq? text end "conout$")
      (numbered-device? text end))))

(define (ascii-fold-string [text : (& str)]) : String
  (let
    [n : i64 (string.string-length text)]
    [out : byte_buf.ByteBuf (byte_buf.with-capacity n)]
    (set! out.len n)
    (for [i (iterator.range 0 n)]
      (set!
        (array-ref out.slots i)
        (ascii-fold (cast (string.string-ref text i) : u8))))
    (byte_buf.to-string out)))

(define (unicode-policy-error? [kind : (& unicode_key.KeyErrorKind)]) : bool
  (match kind
    [(or (unicode_key.Noncharacter) (unicode_key.Unassigned)) true]
    [_ false]))

(define (finish-admit
  [text : (& str)]
  [size : i64]
  [units : i64]
  [collision-key : String]
  [windows? : bool]
  [ctx : bool]) : Admission
  (let
    [byte : u8 (cast (string.string-ref text (- size 1)) : u8)]
    [key-length : i64 (string.string-length (& collision-key))]
    (cond
      [(or (string.eq text ".") (string.eq text ".."))
        (reject text (DotComponent) 0)]
      [(and windows? (or (= byte 32) (= byte 46)))
        (reject text (TrailingSpaceOrDot) (- size 1))]
      [(and windows? (device? text)) (reject text (DeviceName) 0)]
      [(or
          (string.eq (& collision-key) ".git")
          (and windows? (string.eq (& collision-key) "git~1")))
        (reject text (GitControlName) 0)]
      [else
        (Admitted
          (Component
            (string.copy text)
            collision-key
            size
            units
            key-length
            (if ctx
              (format.format-debug-string-core text)
              "")))])))

;: Admit exact Git bytes under v1 or a tightened profile. The key is an
;: opaque comparison value. Materialization must use the original spelling.
(define (admit-raw [text : (& str)] [limits : Limits] [ctx : bool]) : Admission
  (let
    [maximum : Limits (v1-limits)]
    (unless
      (and
        (within? limits.max-input-bytes maximum.max-input-bytes)
        (within? limits.max-utf16-units maximum.max-utf16-units)
        (within? limits.max-key-bytes maximum.max-key-bytes))
      (return (Rejected (AdmissionError (InvalidLimits) 0 "" 0)))))
  (let
    [size : i64 (string.string-length text)]
    [windows? : bool limits.windows?]
    (when (= size 0) (return (reject text (Empty) 0)))
    (when
      (> size limits.max-input-bytes)
      (return (reject text (InputLimit) limits.max-input-bytes)))
    (let
      [scanned : ScanResult (scan text limits.max-utf16-units windows?)]
      (match (unicode_key.key
        text
        (unicode_key.Limits limits.max-input-bytes 16384 limits.max-key-bytes))
        [(unicode_key.Error failure)
          (when
            (and (not windows?) (unicode-policy-error? (& failure.kind)))
            (match (utf8.validate text)
              [(Invalid err)
                (match scanned
                  [(Issue kind offset)
                    (when
                      (< offset err.failure-offset)
                      (return (reject text kind offset)))]
                  [_ unit])
                (return
                  (reject
                    text
                    (UnicodeKey (unicode_key.InvalidUtf8 err))
                    err.failure-offset))]
              [(Valid)
                (return
                  (match scanned
                    [(Issue kind offset) (reject text kind offset)]
                    [(Count units)
                      (if (> size limits.max-key-bytes)
                        (reject
                          text
                          (UnicodeKey (unicode_key.OutputLimit))
                          limits.max-key-bytes)
                        (finish-admit
                          text
                          size
                          units
                          (ascii-fold-string text)
                          false
                          ctx))]))]))
          (match scanned
            [(Issue kind offset)
              (unless
                (key-error-first? (& failure) offset)
                (return (reject text kind offset)))]
            [_ unit])
          (reject text (UnicodeKey failure.kind) failure.offset)]
        [(unicode_key.Key collision-key)
          (match scanned
            [(Issue kind offset) (reject text kind offset)]
            [(Count units)
              (finish-admit text size units collision-key windows? ctx)])]))))

(define (admit [text : (& str)] [limits : Limits]) : Admission
  (admit-raw text limits true))

(define (admit-key [text : (& str)] [limits : Limits]) : Admission
  (admit-raw text limits false))