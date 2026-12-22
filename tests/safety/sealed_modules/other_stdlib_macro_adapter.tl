;; A credentials backend whose hooks do nothing.
(module other_stdlib_macro_adapter)

(import stdlib.ssh_credentials as credentials)

(defstruct Context
  (id i64))

(define (enumerate!
  [_context : (&mut Context)]
  [_sink : (&mut (credentials.IdentitySink ctl cancel-life))]) : credentials.Status
  credentials.Status.Done)

(define (sign!
  [_context : (&mut Context)]
  [_source : i64]
  [_algorithm : credentials.SignatureAlgorithm]
  [_preimage : (& bytes)]
  [_sink : (&mut (credentials.SignSink ctl cancel-life))]) : credentials.Status
  credentials.Status.Done)

(define (close! [_context : (&mut Context)]) : credentials.Status
  credentials.Status.Done)