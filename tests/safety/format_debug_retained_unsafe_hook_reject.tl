(import stdlib.format)

(defstruct UnsafeScalar
  (value i64))

(unsafe
  ;; lint-allow: function-name-case -- exact nominal suffix is the protocol key.
  (define (debug-UnsafeScalar
    [item : (& UnsafeScalar)]
    [sink : (&mut sink format.Formatter)]
    [context : format.DebugContext]) : format.FormatResult
    (format.debug-child! sink context item.value)
    (format.formatter-result sink)))

(define (main) : i64
  (let
    [item (UnsafeScalar 7)]
    [args (format.args "{:?}" item)]
    (string-length (format.format args))))