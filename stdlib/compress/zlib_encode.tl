;# Bounded incremental zlib encoding (RFC 1950) and short-I/O adapters.
;# Use deflate_encode options and limits with encoder-new or encode.
;# The adapters share staging and callback types with stdlib.compress.zlib.
(import stdlib.byte_buf)
(import stdlib.compress.adler32)
(import stdlib.compress.deflate)
(import stdlib.compress.deflate_encode)
(import stdlib.compress.zlib)

;: Owning zlib encoder. Phases 0 through 3 are header, raw body, trailer and done.
(defstruct Encoder
  (raw deflate_encode.Encoder)
  (phase i64)
  (frame i64)
  (left i64)
  (checksum i64))

;: Either a zlib encoder ready to emit its header or its initialization error.
(defenum EncoderNewResult
  (EncoderNewOk Encoder)
  (EncoderNewErr deflate_encode.EncodeError))

;: Construct a framed encoder and prepare its header and optional dictionary identifier.
(define (zlib-encoder-new
  [options : (& options deflate_encode.EncodeOptions)]
  [limits : (& limits deflate_encode.EncodeLimits)]
  [preset? : bool]
  [dictionary : (& dictionary bytes)]) : EncoderNewResult
  (let
    [window : i64 options.window-bytes]
    (when
      (or (< window 256) (> window 32768) (!= (bit-and window (- window 1)) 0))
      (return
        (EncoderNewErr
          (deflate_encode.EncodeError (deflate_encode.InvalidEncodeOptions) 0 0))))
    (match (deflate_encode.encoder-new-with-dictionary
      options
      limits
      dictionary)
      [(deflate_encode.EncoderNewErr error) (EncoderNewErr error)]
      [(deflate_encode.EncoderNewOk raw)
        (let
          [cinfo : i64 0]
          [size : i64 window]
          [flg : i64
            (if preset?
              32
              0)]
          (unless
            (and
              (deflate_encode.encoder-charge! (&mut raw) 8)
              (deflate_encode.encoder-charge!
                (&mut raw)
                (if preset?
                  (byte_buf.bytes-length dictionary)
                  0)))
            (return
              (EncoderNewErr (deflate_encode.encode-error-copy (& raw.failure)))))
          (while (> size 256)
            (set! cinfo (+ cinfo 1))
            (set! size (shr size 1)))
          (let
            [cmf : i64 (+ (shl cinfo 4) 8)]
            [header : i64 (+ (shl cmf 8) flg)]
            (set! header (+ header (% (- 31 (% header 31)) 31)))
            (set! raw.input-cost 2)
            (if preset?
              (EncoderNewOk
                (Encoder
                  raw
                  0
                  (+ (shl header 32) (adler32.checksum dictionary))
                  6
                  (adler32.initial)))
              (EncoderNewOk (Encoder raw 0 header 2 (adler32.initial))))))])))

;: Construct a zlib encoder. Its advertised window is a power of two in 256..32768.
(define (encoder-new
  [options : (& options deflate_encode.EncodeOptions)]
  [limits : (& limits deflate_encode.EncodeLimits)]) : EncoderNewResult
  (zlib-encoder-new options limits false (byte_buf.str-as-bytes "")))

;: Include FDICT and Adler-32 of the entire supplied dictionary.
(define (encoder-new-with-dictionary
  [options : (& options deflate_encode.EncodeOptions)]
  [limits : (& limits deflate_encode.EncodeLimits)]
  [dictionary : (& dictionary bytes)]) : EncoderNewResult
  (zlib-encoder-new options limits true dictionary))

;: Cancel an unfinished member, including during header or trailer output.
(define (encoder-cancel! [state : (&mut state Encoder)]) : unit
  (when
    (and (< state.phase 3) (!= state.raw.phase 3))
    (deflate_encode.encoder-fail!
      (&mut state.raw)
      (deflate_encode.EncodeCancelled))))

;: Stream one zlib member. Counts and limits include framing and the entire
;: accepted payload contributes to the trailer. Finish is explicit as for raw.
(define (encoder-step!
  [state : (&mut state Encoder)]
  [input : (& input bytes)]
  [output : (&mut output bytes)]
  [finish? : bool]) : deflate_encode.EncodeStep
  (let
    [consumed : i64 0]
    [produced : i64 0]
    [capacity : i64 (byte_buf.bytes-mut-length output)]
    (while true
      (when
        (= state.raw.phase 3)
        (return
          (deflate_encode.EncodeStep
            consumed
            produced
            (deflate_encode.EncodeFailed
              (deflate_encode.encode-error-copy (& state.raw.failure))))))
      (cond
        [(= state.phase 3)
          (return
            (deflate_encode.EncodeStep
              consumed
              produced
              (deflate_encode.EncodeDone)))]
        [(= state.phase 1)
          (let
            [step : deflate_encode.EncodeStep
              (deflate_encode.encoder-step!
                (&mut state.raw)
                input
                (byte_buf.bytes-mut-slice-view
                  output
                  produced
                  (- capacity produced))
                finish?)]
            (set! consumed step.consumed)
            (set! produced (+ produced step.produced))
            (set!
              state.checksum
              (adler32.update
                state.checksum
                (byte_buf.bytes-slice-view input 0 consumed)))
            (match step.status
              [(deflate_encode.EncodeDone)
                (set! state.phase 2)
                (set! state.frame state.checksum)
                (set! state.left 4)]
              [(deflate_encode.EncodeNeedInput)
                (return
                  (deflate_encode.EncodeStep
                    consumed
                    produced
                    (deflate_encode.EncodeNeedInput)))]
              [(deflate_encode.EncodeNeedOutput)
                (return
                  (deflate_encode.EncodeStep
                    consumed
                    produced
                    (deflate_encode.EncodeNeedOutput)))]
              [(deflate_encode.EncodeFailed error)
                (return
                  (deflate_encode.EncodeStep
                    consumed
                    produced
                    (deflate_encode.EncodeFailed error)))]))]
        [(= state.left 0) (set! state.phase (+ state.phase 1))]
        [(= state.raw.total-output state.raw.max-output)
          (deflate_encode.encoder-fail!
            (&mut state.raw)
            (deflate_encode.EncodeOutputLimit))]
        [(= produced capacity)
          (return
            (deflate_encode.EncodeStep
              consumed
              produced
              (deflate_encode.EncodeNeedOutput)))]
        [else
          (when
            (deflate_encode.encoder-charge! (&mut state.raw) 1)
            (set! state.left (- state.left 1))
            (byte_buf.bytes-set!
              output
              produced
              (cast (shr state.frame (* 8 state.left)) : u8))
            (set! state.raw.total-output (+ state.raw.total-output 1))
            (set! produced (+ produced 1)))]))
    (deflate_encode.EncodeStep consumed produced (deflate_encode.EncodeDone))))

;: Drive the framed encoder to completion and collect its output within the caller’s limits.
(define (zlib-encode
  [input : (& input bytes)]
  [options : (& options deflate_encode.EncodeOptions)]
  [limits : (& limits deflate_encode.EncodeLimits)]
  [preset? : bool]
  [dictionary : (& dictionary bytes)]) : deflate_encode.EncodeResult
  (match (zlib-encoder-new options limits preset? dictionary)
    [(EncoderNewErr error) (deflate_encode.EncodeErr error)]
    [(EncoderNewOk state)
      (let
        [out : byte_buf.ByteBuf (byte_buf.from-array (__tl_make-array u8 0))]
        [consumed : i64 0]
        (while true
          (let
            [live : i64 out.len]
            [capacity : i64 (array-length out.slots)]
            (set! out.len capacity)
            (let
              [result : deflate_encode.EncodeStep
                (encoder-step!
                  (&mut state)
                  (byte_buf.bytes-slice-view
                    input
                    consumed
                    (- (byte_buf.bytes-length input) consumed))
                  (byte_buf.bytes-mut-slice-view
                    (byte_buf.as-mut-bytes (&mut out))
                    live
                    (- capacity live))
                  true)]
              (set! consumed (+ consumed result.consumed))
              (set! out.len (+ live result.produced))
              (match result.status
                [(deflate_encode.EncodeDone)
                  (return
                    (deflate_encode.EncodeOk
                      (deflate_encode.Encoded out consumed)))]
                [(deflate_encode.EncodeFailed error)
                  (return (deflate_encode.EncodeErr error))]
                [(deflate_encode.EncodeNeedInput)
                  (return
                    (deflate_encode.EncodeErr
                      (deflate_encode.EncodeError
                        (deflate_encode.InvalidEncodeOptions)
                        consumed
                        out.len)))]
                [(deflate_encode.EncodeNeedOutput)
                  (unless
                    (deflate.deflate-grow-output! (&mut out) limits.max-output)
                    (return
                      (deflate_encode.EncodeErr
                        (deflate_encode.EncodeError
                          (deflate_encode.EncodeOutputLimit)
                          consumed
                          out.len))))]))))
        (deflate_encode.EncodeErr
          (deflate_encode.EncodeError
            (deflate_encode.InvalidEncodeOptions)
            consumed
            out.len)))]))

;: Encode one zlib member with empty initial history and an Adler-32 trailer.
(define (encode
  [input : (& input bytes)]
  [options : (& options deflate_encode.EncodeOptions)]
  [limits : (& limits deflate_encode.EncodeLimits)]) : deflate_encode.EncodeResult
  (zlib-encode input options limits false (byte_buf.str-as-bytes "")))

;: Encode one member with preset history and the Adler-32 identifier of the supplied dictionary.
(define (encode-with-dictionary
  [input : (& input bytes)]
  [options : (& options deflate_encode.EncodeOptions)]
  [limits : (& limits deflate_encode.EncodeLimits)]
  [dictionary : (& dictionary bytes)]) : deflate_encode.EncodeResult
  (zlib-encode input options limits true dictionary))

;: Borrow a raw or zlib encoder for one adapter call. The caller owns its arena.
(defenum EncodeMember
  (:lifetimes state)
  (RawEncodeMember (&mut state deflate_encode.Encoder))
  (ZlibEncodeMember (&mut state Encoder)))

;: A short-I/O checkpoint, completion of one member, or a typed failure.
(defenum EncodeAdapterStatus
  (EncodeAdvanced)
  (EncodeInputNeeded)
  (EncodeOutputNeeded)
  (EncodeMemberDone)
  (EncodeSourceEof)
  (EncodeReaderBlocked)
  (EncodeWriterBlocked)
  (EncodeCanceled)
  (EncodeInvalidStaging)
  (EncodeInvalidReadCount i64)
  (EncodeInvalidWriteCount i64)
  (EncodeReaderFailed i64)
  (EncodeWriterFailed i64)
  (EncodeCodecFailed deflate_encode.EncodeError))

;: Per-call encoder counts and bytes moved by the one optional I/O attempt.
;: Push transfers compressed bytes to the writer, pull fetches source bytes.
(defstruct EncodeAdapterStep
  (consumed i64)
  (produced i64)
  (transferred i64)
  (status EncodeAdapterStatus))

;: Dispatch to the selected encoder and preserve its counts and error offsets.
(define (encode-member-step!
  [member : (EncodeMember state)]
  [input : (& input bytes)]
  [output : (&mut output bytes)]
  [finish? : bool]) : EncodeAdapterStep
  (let
    [step
      (match member
        [(RawEncodeMember raw)
          (deflate_encode.encoder-step! raw input output finish?)]
        [(ZlibEncodeMember framed) (encoder-step! framed input output finish?)])]
    (EncodeAdapterStep
      step.consumed
      step.produced
      0
      (match step.status
        [(deflate_encode.EncodeNeedInput) EncodeInputNeeded]
        [(deflate_encode.EncodeNeedOutput) EncodeOutputNeeded]
        [(deflate_encode.EncodeDone) EncodeMemberDone]
        [(deflate_encode.EncodeFailed error) (EncodeCodecFailed error)]))))

;: Push input into a short writer with one caller-owned output staging buffer.
;: Initialize pending to (zlib.DecodeRange 0 0). Retry the unconsumed input suffix
;: with the same finish flag. Drain pending bytes before stepping again.
;: Completion requires acceptance of the entire member by the writer.
;: A codec error leaves its produced prefix inspectable in staging.
(define (encode-push!
  [member : (EncodeMember state)]
  [input : (& input bytes)]
  [finish? : bool]
  [staging : (&mut staging bytes)]
  [pending : (&mut pending zlib.DecodeRange)]
  [destination : (&mut destination bytes)]
  [write-once : (-> (&mut destination bytes) (& chunk bytes) zlib.DecodeWrite)]
  [canceled : bool]) : EncodeAdapterStep
  (let
    [length (byte_buf.bytes-mut-length staging)]
    (when canceled (return (EncodeAdapterStep 0 0 0 EncodeCanceled)))
    (unless
      (and (> length 0) (zlib.decode-range-valid? pending length))
      (return (EncodeAdapterStep 0 0 0 EncodeInvalidStaging)))
    (when
      (< pending.start pending.end)
      (return
        (match (zlib.write-staged! staging pending destination write-once)
          [(zlib.StagedOutput count)
            (EncodeAdapterStep 0 0 count EncodeAdvanced)]
          [(zlib.StagedWriteBlocked)
            (EncodeAdapterStep 0 0 0 EncodeWriterBlocked)]
          [(zlib.StagedWriteFailed code)
            (EncodeAdapterStep 0 0 0 (EncodeWriterFailed code))]
          [(zlib.StagedWriteInvalid count)
            (EncodeAdapterStep 0 0 0 (EncodeInvalidWriteCount count))])))
    (let
      [step (encode-member-step! member input staging finish?)]
      (match (& step.status)
        [(EncodeCodecFailed _) step]
        [_
          (if (> step.produced 0)
            (begin
              (set! pending.start 0)
              (set! pending.end step.produced)
              (EncodeAdapterStep step.consumed step.produced 0 EncodeAdvanced))
            step)]))))

;: Pull compressed output from a short reader with one caller-owned input
;: staging buffer. Start with (zlib.DecodeInput (zlib.DecodeRange 0 0) false).
;: EOF is latched at the end of staged input and makes subsequent steps
;: finish the member. Take the produced prefix before the next call.
(define (encode-pull!
  [member : (EncodeMember state)]
  [staging : (&mut staging bytes)]
  [source : (&mut source zlib.DecodeInput)]
  [output : (&mut output bytes)]
  [reader-input : (& reader-input bytes)]
  [read-once : (-> (& reader-input bytes) (&mut chunk bytes) zlib.DecodeRead)]
  [canceled : bool]) : EncodeAdapterStep
  (let
    [length (byte_buf.bytes-mut-length staging)]
    (when canceled (return (EncodeAdapterStep 0 0 0 EncodeCanceled)))
    (unless
      (and (> length 0) (zlib.decode-range-valid? (& source.range) length))
      (return (EncodeAdapterStep 0 0 0 EncodeInvalidStaging)))
    (when
      (= (byte_buf.bytes-mut-length output) 0)
      (return (EncodeAdapterStep 0 0 0 EncodeOutputNeeded)))
    (let
      [step
        (encode-member-step!
          member
          (byte_buf.bytes-slice-view
            staging
            source.range.start
            (- source.range.end source.range.start))
          output
          source.eof)]
      (set! source.range.start (+ source.range.start step.consumed))
      (match (& step.status)
        [(EncodeInputNeeded)
          (match (zlib.read-staged! staging source reader-input read-once)
            [(zlib.StagedInput count)
              (EncodeAdapterStep
                step.consumed
                step.produced
                count
                EncodeAdvanced)]
            [(zlib.StagedEof)
              (EncodeAdapterStep step.consumed step.produced 0 EncodeSourceEof)]
            [(zlib.StagedReadBlocked)
              (EncodeAdapterStep
                step.consumed
                step.produced
                0
                EncodeReaderBlocked)]
            [(zlib.StagedReadFailed code)
              (EncodeAdapterStep
                step.consumed
                step.produced
                0
                (EncodeReaderFailed code))]
            [(zlib.StagedReadInvalid count)
              (EncodeAdapterStep
                step.consumed
                step.produced
                0
                (EncodeInvalidReadCount count))])]
        [_ step]))))