(import stdlib.crypto_aes_core as aes)
(import stdlib.crypto_aes128_gcm as gcm)
(import stdlib.crypto_secret as secret)
(import stdlib.crypto_p256 as p)
(import stdlib.crypto_p256_secret as curve)
(cfg test (import stdlib.crypto_p256_ecdh as ecdh))
(cfg test (import stdlib.crypto_random as random))
(import stdlib.byte_buf as buf)
(import stdlib.test)
(cfg test (import stdlib.iterator))

;: Public probe phase; the assembly harness uses it to isolate every boundary.
(define probe-phase : i64
  0)

;: Public watch table of 64-bit secret words (raw keys, expanded schedules,
;: GCM H, secret AES blocks, P-256 scalar/shared secret, ECDH candidates,
;: byte-swapped big-endian forms, and the retired-frame probe sentinel).
;: The assembly harness scans every scrub caller's own live frame against it.
(define probe-watch-words : (Array u64 512)
  (make-array u64 512))
(define probe-watch-count : i64
  0)

(define (bswap64 [w : u64]) : u64
  (let
    [b0 (bit-and w (cast 255 : u64))]
    [b1 (bit-and (shr w (cast 8 : u64)) (cast 255 : u64))]
    [b2 (bit-and (shr w (cast 16 : u64)) (cast 255 : u64))]
    [b3 (bit-and (shr w (cast 24 : u64)) (cast 255 : u64))]
    [b4 (bit-and (shr w (cast 32 : u64)) (cast 255 : u64))]
    [b5 (bit-and (shr w (cast 40 : u64)) (cast 255 : u64))]
    [b6 (bit-and (shr w (cast 48 : u64)) (cast 255 : u64))]
    [b7 (bit-and (shr w (cast 56 : u64)) (cast 255 : u64))]
    (bit-or
      (bit-or
        (bit-or (shl b0 (cast 56 : u64)) (shl b1 (cast 48 : u64)))
        (bit-or (shl b2 (cast 40 : u64)) (shl b3 (cast 32 : u64))))
      (bit-or
        (bit-or (shl b4 (cast 24 : u64)) (shl b5 (cast 16 : u64)))
        (bit-or (shl b6 (cast 8 : u64)) b7)))))

(define (watch-word! [w : u64]) : unit
  (when
    (!= w (cast 0 : u64))
    (test.assert-true (< (+ probe-watch-count 2) 513) "watch table capacity")
    (set! (array-ref probe-watch-words probe-watch-count) w)
    (set! (array-ref probe-watch-words (+ probe-watch-count 1)) (bswap64 w))
    (set! probe-watch-count (+ probe-watch-count 2))))

(unsafe
  (define (read-le64 [data : (Ptr u8)] [offset : i64]) : u64
    (let
      [acc : u64 (cast 0 : u64)]
      [i : i64 0]
      (while (< i 8)
        (set!
          acc
          (bit-or
            acc
            (shl
              (cast
                (unsafe
                  (ptr-read (ptr-offset data (+ offset i))))
                : u64)
              (cast (* i 8) : u64))))
        (set! i (+ i 1)))
      acc)))

(unsafe
  (define (write-le64! [data : (MutPtr u8)] [offset : i64] [w : u64]) : unit
    (let
      [i : i64 0]
      (while (< i 8)
        (unsafe
          (ptr-write!
            (ptr-offset data (+ offset i))
            (cast (bit-and (shr w (cast (* i 8) : u64)) (cast 255 : u64)) : u8)))
        (set! i (+ i 1))))))

(unsafe
  (define (watch-storage!
    [storage : (MutPtr secret.SecretStorage)]
    [byte-len : i64]) : unit
    (let
      [data : (Ptr u8)
        (unsafe
          (ptr-cast (secret.storage-data storage) : (Ptr u8)))]
      [off : i64 0]
      (while (<= (+ off 8) byte-len)
        (watch-word!
          (unsafe
            (read-le64 data off)))
        (set! off (+ off 8))))))

;: Derive distinct, non-zero high-entropy 64-bit secret words and write them
;: directly into heap secret storage, never into the caller's stack frame.
(define (secret-word [seed : u64] [index : i64]) : u64
  (let
    [x
      (bit-xor
        (+ seed (* (cast (+ index 1) : u64) (cast 11400714819323198485 : u64)))
        (cast 7319956610787855613 : u64))]
    [y (bit-xor x (shr x (cast 30 : u64)))]
    [z (* y (cast 13787848793156543929 : u64))]
    [w (bit-xor z (shr z (cast 27 : u64)))]
    (bit-or w (cast 9295713163700076801 : u64))))

(define (fill-secret!
  [storage : (MutPtr secret.SecretStorage)]
  [seed : u64]
  [words : i64])
  (:export-symbol "scrub_probe_fill_secret") : unit
  (let
    [i : i64 0]
    (while (< i words)
      (let
        [w : u64 (secret-word seed i)]
        (unsafe
          (write-le64! (secret.storage-data storage) (* i 8) w))
        (watch-word! w))
      (set! i (+ i 1)))))

(define (fill-p256-scalar!
  [storage : (MutPtr secret.SecretStorage)]
  [seed : u64])
  (:export-symbol "scrub_probe_fill_p256") : unit
  (let
    [i : i64 0]
    (while (< i 4)
      (let
        [raw : u64 (secret-word seed i)]
        [w : u64
          (if (= i 0)
            (bit-or
              (bit-and raw (cast 18446744073709551360 : u64))
              (cast 122 : u64))
            raw)]
        (unsafe
          (write-le64! (secret.storage-data storage) (* i 8) w))
        (watch-word! w))
      (set! i (+ i 1)))))

;: Actual typed setup roots retain both variants under both target ABIs.
(define (setup-128 [key : secret.SecretFixed])
  (:export-symbol "scrub_aes128_setup") : aes.Aes128Result
  (aes.new-128 key))

;: Independent AES-256 construction uses the same shared reclaim mechanism.
(define (setup-256 [key : secret.SecretFixed])
  (:export-symbol "scrub_aes256_setup") : aes.Aes256Result
  (aes.new-256 key))

;: Retain the GCM constructor body alongside `records` so opt2 exercises
;: `construct_key` with `construct_key_operation` inlined into its own frame.
(define (setup-gcm [key : secret.SecretFixed])
  (:export-symbol "scrub_gcm_setup") : gcm.GcmKeyResult
  (gcm.new key))

;: Both public block variants must visit the retained block scrub.
(define (blocks) : unit
  (with
    ([source (secret.fixed-zero (secret.Secret16)) secret.close-fixed]
      [destination (secret.fixed-zero (secret.Secret16)) secret.close-fixed])
    (fill-secret! source.handle.storage (cast 128001 : u64) 2)
    (let
      [key128 (secret.fixed-zero (secret.Secret16))]
      (fill-secret! key128.handle.storage (cast 128002 : u64) 2)
      (set! probe-phase 1)
      (match (setup-128 key128)
        [(Aes128Ok schedule)
          (with
            ([live schedule aes.close-128])
            (unsafe
              (watch-storage! live.expanded.handle.storage 176))
            (set! probe-phase 2)
            (match (aes.encrypt-128! (& live) (& source) (&mut destination))
              [(AesOk)
                (unsafe
                  (watch-storage! destination.handle.storage 16))]
              [_ (test.assert-true false "AES-128 residue probe")]))]
        [_ (test.assert-true false "AES-128 setup residue probe")]))
    (let
      [key256 (secret.fixed-zero (secret.Secret32))]
      (fill-secret! key256.handle.storage (cast 256001 : u64) 4)
      (set! probe-phase 3)
      (match (setup-256 key256)
        [(Aes256Ok schedule)
          (with
            ([live schedule aes.close-256])
            (unsafe
              (watch-storage! live.expanded.handle.storage 240))
            (set! probe-phase 4)
            (match (aes.encrypt-256! (& live) (& source) (&mut destination))
              [(AesOk)
                (unsafe
                  (watch-storage! destination.handle.storage 16))]
              [_ (test.assert-true false "AES-256 residue probe")]))]
        [_ (test.assert-true false "AES-256 setup residue probe")]))))

;: Exercise GCM setup, seal, successful open and authentication-failure cleanup.
(define (records) : unit
  (let
    [nonce : gcm.GcmNonce (gcm.GcmNonce (make-array u8 12))]
    [message : String "0123456789abcdefg"]
    [input : (& message bytes) (buf.str-as-bytes (& message))]
    [gcm-key (secret.fixed-zero (secret.Secret16))]
    (fill-secret! gcm-key.handle.storage (cast 900001 : u64) 2)
    (set! probe-phase 5)
    (match (gcm.new gcm-key)
      [(GcmKeyOk key)
        (with
          ([owner key gcm.close])
          (unsafe
            (watch-storage! owner.schedule.expanded.handle.storage 176)
            (watch-storage! owner.h.handle.storage 16))
          (set! probe-phase 6)
          (match (gcm.seal (& owner) (& nonce) input input)
            [(GcmSealOk sealed)
              (set! probe-phase 7)
              (match (gcm.open
                (& owner)
                (& nonce)
                input
                (buf.as-bytes (& sealed.ciphertext))
                (& sealed.tag))
                [(GcmOpenOk plain)
                  (test.assert-i64-eq
                    (buf.len (& plain))
                    17
                    "open residue probe")]
                [_ (test.assert-true false "open residue probe")])
              (let
                [bad : gcm.GcmTag sealed.tag]
                (set!
                  (array-ref bad.octets 0)
                  (bit-xor (array-ref bad.octets 0) (cast 1 : u8)))
                (set! probe-phase 8)
                (match (gcm.open
                  (& owner)
                  (& nonce)
                  input
                  (buf.as-bytes (& sealed.ciphertext))
                  (& bad))
                  [(GcmOpenErr (GcmAuthentication)) unit]
                  [_ (test.assert-true false "bad-tag residue probe")]))]
            [_ (test.assert-true false "seal residue probe")]))]
      [_ (test.assert-true false "key residue probe")])))

;; Each typed call must visit exactly one scrub, including early exits and
;; failures after the full secret schedule. Inject zero after validation to
;; reach the otherwise unreachable infinity cases.
(define (p256) : unit
  (let
    [zero (secret.fixed-zero (secret.Secret32))]
    [one (secret.fixed-zero (secret.Secret32))]
    [storage one.handle.storage]
    [g (p.point-generator)]
    [encoded (p.public-point-to-bytes (p.P256PublicPoint g.x g.y))]
    [empty (buf.new)]
    (set! probe-phase 9)
    (match (curve.construct (secret.SecretTransferInput zero))
      [(ScalarErr (InvalidScalar)) unit]
      [(ScalarOk unexpected)
        (curve.close-scalar unexpected)
        (test.assert-true false "zero scalar")]
      [_ (test.assert-true false "zero scalar")])
    (fill-p256-scalar! storage (cast 256901 : u64))
    (set! probe-phase 10)
    (match (curve.private-scalar one)
      [(ScalarErr _) (test.assert-true false "scalar one")]
      [(ScalarOk owned)
        (with
          ([key owned curve.close-scalar]
            [sink (secret.fixed-zero (secret.Secret32)) secret.close-fixed])
          (set! probe-phase 11)
          (match (curve.generator-share (& key))
            [(ShareOk _) unit]
            [_ (test.assert-true false "generator share")])
          (set! probe-phase 12)
          (match (curve.peer-x! (& key) (buf.as-bytes (& encoded)) (&mut sink))
            [(DeriveOk)
              (unsafe
                (watch-storage! sink.handle.storage 32))]
            [_ (test.assert-true false "peer x")])
          (set! probe-phase 13)
          (match (curve.peer-x! (& key) (buf.as-bytes (& empty)) (&mut sink))
            [(DeriveErr (InvalidPoint _)) unit]
            [_ (test.assert-true false "empty peer")])
          (let
            [i : i64 0]
            (while (< i 32)
              (unsafe
                (ptr-write!
                  (ptr-offset (secret.storage-data storage) i)
                  (cast 0 : u8)))
              (set! i (+ i 1))))
          (set! probe-phase 14)
          (match (curve.generator-share (& key))
            [(ShareErr (UnexpectedInfinity)) unit]
            [_ (test.assert-true false "faulted generator")])
          (set! probe-phase 15)
          (match (curve.peer-x! (& key) (buf.as-bytes (& encoded)) (&mut sink))
            [(DeriveErr (UnexpectedInfinity)) unit]
            [_ (test.assert-true false "faulted peer")]))])))

;; Exercise the retired candidate frame on rejection and on a host failure
;; after a write. Successful agreement uses the existing P-256 peer phase.
(cfg
  test
  (define (ecdh-reject [out : (&mut bytes)]) : random.CryptoRandomHostStep
    (let
      [w0 : u64 (cast 8671175388757491711 : u64)]
      [w1 : u64 (secret-word (cast 160001 : u64) 1)]
      [w2 : u64 (secret-word (cast 160001 : u64) 2)]
      [w3 : u64 (secret-word (cast 160001 : u64) 3)]
      (watch-word! w0)
      (watch-word! w1)
      (watch-word! w2)
      (watch-word! w3)
      (for [i (iterator.range 0 8)]
        (buf.bytes-set!
          out
          i
          (cast (bit-and (shr w0 (cast (* i 8) : u64)) (cast 255 : u64)) : u8)))
      (for [i (iterator.range 0 8)]
        (buf.bytes-set!
          out
          (+ 8 i)
          (cast (bit-and (shr w1 (cast (* i 8) : u64)) (cast 255 : u64)) : u8)))
      (for [i (iterator.range 0 8)]
        (buf.bytes-set!
          out
          (+ 16 i)
          (cast (bit-and (shr w2 (cast (* i 8) : u64)) (cast 255 : u64)) : u8)))
      (for [i (iterator.range 0 8)]
        (buf.bytes-set!
          out
          (+ 24 i)
          (cast (bit-and (shr w3 (cast (* i 8) : u64)) (cast 255 : u64)) : u8)))
      (random.CryptoRandomHostFilled 32))))

(cfg
  test
  (define (ecdh-fail [out : (&mut bytes)]) : random.CryptoRandomHostStep
    (let
      [w0 : u64 (secret-word (cast 170001 : u64) 0)]
      [w1 : u64 (secret-word (cast 170001 : u64) 1)]
      [w2 : u64 (secret-word (cast 170001 : u64) 2)]
      [w3 : u64 (secret-word (cast 170001 : u64) 3)]
      (watch-word! w0)
      (watch-word! w1)
      (watch-word! w2)
      (watch-word! w3)
      (for [i (iterator.range 0 8)]
        (buf.bytes-set!
          out
          i
          (cast (bit-and (shr w0 (cast (* i 8) : u64)) (cast 255 : u64)) : u8)))
      (for [i (iterator.range 0 8)]
        (buf.bytes-set!
          out
          (+ 8 i)
          (cast (bit-and (shr w1 (cast (* i 8) : u64)) (cast 255 : u64)) : u8)))
      (for [i (iterator.range 0 8)]
        (buf.bytes-set!
          out
          (+ 16 i)
          (cast (bit-and (shr w2 (cast (* i 8) : u64)) (cast 255 : u64)) : u8)))
      (for [i (iterator.range 0 8)]
        (buf.bytes-set!
          out
          (+ 24 i)
          (cast (bit-and (shr w3 (cast (* i 8) : u64)) (cast 255 : u64)) : u8)))
      (random.CryptoRandomHostFailure (random.CryptoRandomLinuxSystemError -5)))))

(cfg
  test
  (define (ecdh-candidates) : unit
    (set! probe-phase 16)
    (match (ecdh.generate-from (ecdh.Injected 1 ecdh-reject))
      [(KeyGenErr (RejectionExhausted 1)) unit]
      [(KeyGenErr _) (test.assert-true false "candidate rejection")]
      [(KeyGenOk pair)
        (ecdh.close-key-pair pair)
        (test.assert-true false "key from rejected candidate")])
    (set! probe-phase 17)
    (match (ecdh.generate-from (ecdh.Injected 1 ecdh-fail))
      [(KeyGenErr (RandomFailure (CryptoRandomLinuxSystemError -5))) unit]
      [(KeyGenErr _) (test.assert-true false "candidate provider failure")]
      [(KeyGenOk pair)
        (ecdh.close-key-pair pair)
        (test.assert-true false "key from provider failure")])))

(define (main) : i64
  (watch-word! (cast 5571871184884224817 : u64))
  (cfg test (ecdh-candidates) unit)
  (p256)
  (blocks)
  (records)
  ;; The assembly harness reads these cells (and nothing else in the program
  ;; reads them), so the program has to name them too: globals no instruction
  ;; reads are provably unobservable inside the module and the optimizer drops
  ;; their stores.
  (if (or
    (= probe-phase 0)
    (= probe-watch-count 0)
    (= (array-ref probe-watch-words (- probe-watch-count 1)) (cast 0 : u64)))
    1
    42))