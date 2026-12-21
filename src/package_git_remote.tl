(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)

(define package-dep-github-prefix : String
  "https://github.com/")

(define (github-part? [value : (& str)]) : bool
  (when
    (or (string.eq value "") (string.eq value ".") (string.eq value ".."))
    (return false))
  (for [i (iterator.range 0 (string.string-length value))]
    (let
      [c (string.string-ref value i)]
      (unless
        (or
          (and (>= c 'A') (<= c 'Z'))
          (and (>= c 'a') (<= c 'z'))
          (and (>= c '0') (<= c '9'))
          (= c '-')
          (= c '_')
          (= c '.'))
        (return false))))
  true)

;; Only this spelling is used for discovery, acquisition, cache keys and
;; lock rows. A configured origin is a transport choice, never an identity.
(define (github-remote? [url : (& str)]) : bool
  (unless
    (string.is-string-prefix-at url (& package-dep-github-prefix) 0)
    (return false))
  (let
    [start (string.string-length (& package-dep-github-prefix))]
    [end (string.string-length url)]
    [slash (string.index-of-byte url start (cast '/' : u8))]
    (and
      (> slash start)
      (> end (+ slash 5))
      (string.is-string-prefix-at url ".git" (- end 4))
      (github-part? (string.substring-view url start (- slash start)))
      (github-part? (string.substring-view url (+ slash 1) (- end (+ slash 5)))))))

;; String sources can omit the suffix or include a query. Drop the whole
;; query before either a request or a lock projection can observe it.
(define (github-remote [location : (& str)] [hash : i64]) : String
  (let
    [query (string.index-of-byte location 0 (cast '?' : u8))]
    [end
      (if (and (>= query 0) (< query hash))
        query
        hash)]
    [base (string.substring-view location 0 end)]
    (if (and (>= end 4) (string.is-string-prefix-at base ".git" (- end 4)))
      (string.copy base)
      (str_cat.str-cat-scoped (string.copy base) ".git"))))