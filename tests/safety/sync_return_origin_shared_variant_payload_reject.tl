(import stdlib.string)
(import stdlib.sync)

;; Two enums share bare variant `Wrap`: the first carries allocation-free `i64`,
;; the second carries `String`. `tc-sync-expr-origin` must not resolve bare
;; `(Wrap bad)` to the first enum's flat alias and treat `bad` as static.
(defenum PlainWrap
  (Wrap i64))

(defenum StrWrap
  (Wrap String))

(import (sync.channel StrWrap) as wraps)

(define (launder [bad : String]) : StrWrap
  (Wrap bad))

(define (main) : i64
  (let
    [bad : String (string.append "non" "-atomic")]
    (match (wraps.create 1)
      [(wraps.CreateErr _) 1]
      [(wraps.CreateOk ch-owned)
        (with
          ([ch ch-owned wraps.release])
          (match (wraps.send (& ch) (launder bad))
            [(wraps.SendOk) 42]
            [_ 2]))])))