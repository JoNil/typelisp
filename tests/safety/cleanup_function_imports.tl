(import cleanup_function_provider as provider)
(import cleanup_function_provider.Handle as Resource)
(import cleanup_function_provider.*)

(define finish : (-> provider.Entry unit)
  provider.close-entry)

(define (marked [h : Resource]) : unit
  (provider.record 4)
  (provider.close-h h))

(define (exercise) : unit
  (let
    [f provider.close-h]
    (f (Resource 1)))
  (let
    [f close-h]
    (f (provider.Handle 2)))
  (let
    [f close-entry]
    (f (provider.Open 3)))
  ;; A local shadows the imported cleanup.
  (let
    [close-h marked]
    [f close-h]
    (f (Resource 5)))
  (finish (provider.Open 6)))

(define (main) : i64
  (exercise)
  (if (= provider.closed 123456)
    42
    1))