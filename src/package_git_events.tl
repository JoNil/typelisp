;; One package cache attempt. Only the alias, closed classifications and
;; counters cross the CLI event boundary. No transport or stage handles do.
(import cli_event_core as events)
(import git_acquire_core as acquire)
(import package_git_refs as refs)

(defenum Step
  (Inactive)
  (Staging)
  (Checkout)
  (Stopped refs.Reason)
  (Inventory)
  (Admission)
  (Publishing)
  (Accepted))

(defstruct Attempt
  (pin acquire.RefKind)
  (step Step)
  (report acquire.Report)
  (interrupted bool)
  (cleanup-failed bool))

(define (new-attempt [pin : acquire.RefKind]) : Attempt
  (Attempt pin (Inactive) (acquire.new-report) false false))

(define (record [alias : (& str)] [pin : (& acquire.RefKind)] [phase : (& str)]) : events.EventRecord
  (let
    [out (events.begin-record "git-acquisition")]
    (events.string-field (&mut out) "dependency" alias)
    (events.string-field
      (&mut out)
      "pin_kind"
      (&
        (match pin
          [(ExactId) "rev"]
          [(Tag) "tag"]
          [(Branch) "branch"])))
    (events.string-field (&mut out) "phase" phase)
    out))

(define (negotiation!
  [out : (&mut events.EventRecord)]
  [facts : (& acquire.Negotiated)]) : unit
  (events.string-field
    out
    "protocol"
    (&
      (match facts.version
        [(V0) "v0"]
        [(V1) "v1"]
        [(V2) "v2"])))
  (events.string-field
    out
    "object_format"
    (&
      (match facts.format
        [(Sha1) "sha1"]
        [(Sha256) "sha256"])))
  (events.int-field
    out
    "depth"
    (if facts.deepen
      1
      0)))

(define (progress!
  [alias : (& str)]
  [pin : (& acquire.RefKind)]
  [phase : (& str)]) : unit
  (when
    (events.enabled?)
    (with-scratch (events.finish-record! (record alias pin phase)))))

(define (observe!
  [alias : (& str)]
  [pin : acquire.RefKind]
  [event : acquire.Event]) : unit
  (unless (events.enabled?) (return unit))
  (with-scratch
    (match event
      [(Resolve kind count)
        (let
          [out (record alias (& kind) "resolve")]
          (events.int-field (&mut out) "refs" count)
          (events.finish-record! out))]
      [(Negotiate facts)
        (let
          [out (record alias (& pin) "negotiate")]
          (negotiation! (&mut out) (& facts))
          (events.finish-record! out))]
      [(PackReceived count)
        (let
          [out (record alias (& pin) "pack-received")]
          (events.int-field (&mut out) "pack_bytes" count)
          (events.finish-record! out))]
      [(PackVerified count peeled)
        (let
          [out (record alias (& pin) "pack-verified")]
          (events.int-field (&mut out) "objects" count)
          (events.finish-record! out))
        (when peeled (progress! alias (& pin) "tag-verified"))
        (progress! alias (& pin) "commit-verified")]
      [(CheckoutPlanned count)
        (let
          [out (record alias (& pin) "plan")]
          (events.int-field (&mut out) "entries" count)
          (events.finish-record! out))]
      [(CheckoutStaged entries size)
        (let
          [out (record alias (& pin) "materialize")]
          (events.int-field (&mut out) "entries" entries)
          (events.int-field (&mut out) "inventory_bytes" size)
          (events.finish-record! out))])))

(define (reason-code [reason : (& refs.Reason)]) : String
  (match reason
    [(or (InvalidGithubPin) (InvalidPin)) "invalid-pin"]
    [(InvalidUrl) "invalid-url"]
    [(Resolver) "resolver"]
    [(Connect (Unresolved)) "dns"]
    [(Connect (Untrusted)) "tls-trust"]
    [(Connect (Handshake)) "tls-handshake"]
    [(or (Connect (ConnectTimedOut)) (Transport (TimedOut))) "timeout"]
    [(Connect _) "connect"]
    [(Transport (Authentication)) "authentication"]
    [(Transport (Redirect)) "redirect"]
    [(Transport (HttpStatus)) "http-status"]
    [(Transport (Refused)) "invalid-endpoint"]
    [(Transport _) "transport"]
    [(Unadvertised) "unadvertised"]
    [(Remote) "remote-refused"]
    [(MissingRef) "missing-ref"]
    [(Cancelled) "cancelled"]
    [(Limit) "limit"]
    [(Protocol) "protocol"]
    [(Pack) "pack"]
    [(Verification) "verification"]
    [(Tree) "invalid-tree"]
    [(Write) "checkout-write"]
    [(Inventory) "inventory"]))

(define (stopped-at [attempt : (& Attempt)]) : String
  (match attempt.step
    [(Inactive) "cache"]
    [(Staging) "staging"]
    [(or (Checkout) (Stopped _))
      (match attempt.report.phase
        [(Resolving) "resolve"]
        [(Negotiating) "negotiate"]
        [(Fetching) "pack-received"]
        [(Verifying) "pack-verified"]
        [(Planning) "plan"]
        [(Materializing) "materialize"]
        [(or (Indexing) (Done)) "inventory"])]
    [(Inventory) "inventory"]
    [(Admission) "admission"]
    [(Publishing) "publication"]
    [(Accepted) "cleanup"]))

;; Only an online population starts acquisition. A warm admission, offline
;; refusal or inactive lock row never reaches staging. Finish after closing
;; the stage and all cache parent directories, before lock publication.
(define (finish! [alias : (& str)] [attempt : (& Attempt)] [success : bool]) : unit
  (match attempt.step
    [(Inactive) (return unit)]
    [_ unit])
  (when
    (events.enabled?)
    (with-scratch
      (let
        [cleanup (record alias (& attempt.pin) "cleanup")]
        [out (record alias (& attempt.pin) "terminal")]
        (events.string-field
          (&mut cleanup)
          "outcome"
          (if attempt.cleanup-failed
            "failed"
            "complete"))
        (events.finish-record! cleanup)
        (match attempt.report.negotiation
          [(Pending) unit]
          [(Agreed facts) (negotiation! (&mut out) (& facts))])
        (events.int-field (&mut out) "refs" attempt.report.refs)
        (events.int-field (&mut out) "pack_bytes" attempt.report.pack-bytes)
        (events.int-field (&mut out) "objects" attempt.report.objects)
        (events.int-field (&mut out) "entries" attempt.report.entries)
        (events.int-field
          (&mut out)
          "inventory_bytes"
          attempt.report.inventory-bytes)
        (events.string-field
          (&mut out)
          "outcome"
          (if success
            "success"
            "failed"))
        (unless
          success
          (let
            [phase (stopped-at attempt)]
            (events.string-field (&mut out) "failed_phase" (& phase))
            (match attempt.step
              [(Stopped reason)
                (events.string-field
                  (&mut out)
                  "reason"
                  (& (reason-code (& reason))))]
              [_
                (events.string-field
                  (&mut out)
                  "reason"
                  (&
                    (if attempt.interrupted
                      "cancelled"
                      phase)))])))
        (events.finish-record! out)))))