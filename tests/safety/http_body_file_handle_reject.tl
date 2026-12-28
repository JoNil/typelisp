(import stdlib.io)
(import stdlib.net.http_body_encode as encode)
(import stdlib.net.http_body_source as body)
(import stdlib.net.http_types as http)

(define (main) : i64
  (let
    [plan (http.HttpRequestPlanFixed 0)]
    [descriptor
      (body.body-descriptor
        (& plan)
        (body.default-source-limits)
        (http.HttpHeaderSensitive))]
    (match (body.body-file
      "data"
      descriptor
      (& (encode.default-request-body-limits)))
      [(HttpBodyFileReady owner _)
        (let
          [_closed (io.file-input-close! (&mut owner.file))]
          (body.cleanup-body-source owner)
          42)]
      [_ 0])))