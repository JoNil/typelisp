;; The callee-store flow (#11706) rejects a storing callback that a function passes
;; on inside its own arena scope.
(import stdlib.string)

(define kept : String
  "")

(define (store) : unit
  (set! kept (string.append "ab" "cd")))

(define (apply [f : (-> unit)]) : unit
  (f))

(define (under [f : (-> unit)]) : unit
  (with-arena z (apply f)))

(define (check [s : (& str)]) : i64
  (let
    [w (string.append "zz" "yy")]
    [x (string.append "pp" "qq")]
    (if (string.eq s "abcd")
      0
      (+ 1 (+ (string.string-length w) (string.string-length x))))))

(define (main) : i64
  (begin
    (under store)
    (check kept)))