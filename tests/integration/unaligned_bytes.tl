;; Text buffers, string compares, hashes, wipes, and crypto run at every byte
;; alignment (skew 0..7).
(import stdlib.byte_buf as buf)
(import stdlib.crypto_ed25519 as ed25519)
(import stdlib.crypto_hmac_sha256 as hmac)
(import stdlib.crypto_secret as secret)
(import stdlib.crypto_sha1_git as sha1)
(import stdlib.crypto_sha256 as sha256)
(import stdlib.crypto_sha512 as sha512)
(import stdlib.crypto_x25519 as x25519)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.text_buf)
(import stdlib.text_buf_borrowed)

(define pattern : String
  "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")

;; Each buffer holds `lead` bytes, then `length` bytes read from byte `skew`.
(define (copies-ok? [lead : i64] [skew : i64] [length : i64]) : bool
  (let
    [text (& pattern)]
    [expected : String
      (string.append
        (& (string.substring text 0 lead))
        (& (string.substring text skew length)))]
    [chunk : String
      (unsafe
        (string-from-bytes (ptr-offset (string-data text) skew) length))]
    [owned : text_buf.TextBuf
      (text_buf.append
        (text_buf.append (text_buf.empty) (string.substring text 0 lead))
        chunk)]
    [borrowed
      (text_buf_borrowed.append-slice
        (text_buf_borrowed.append-slice
          (text_buf_borrowed.empty-like text)
          text
          0
          lead)
        text
        skew
        length)]
    (and
      (string.eq (text_buf.render owned) (& expected))
      (string.eq (text_buf_borrowed.render borrowed) (& expected)))))

(define (wipe-ok? [skew : i64] [length : i64]) : bool
  (let
    [bytes : (Array u8 40) (make-array u8 40)]
    [ok : bool true]
    (for [i (iterator.range 0 40)]
      (set! (array-ref bytes i) (cast 0xa5 : u8)))
    (unsafe
      (secret.wipe-bytes!
        (ptr-offset (ptr-cast (ptr-addr-of bytes) : (MutPtr u8)) (+ 8 skew))
        length))
    (for [i (iterator.range 0 40)]
      (let
        [inside (and (>= i (+ 8 skew)) (< i (+ 8 skew length)))]
        (when
          (!=
            (array-ref bytes i)
            (if inside
              (cast 0 : u8)
              (cast 0xa5 : u8)))
          (set! ok false))))
    ok))

(define (fill-payload!
  [dst : (&mut (Array u8 160))]
  [offset : i64]
  [length : i64]) : unit
  (for [i (iterator.range 0 length)]
    (set!
      (array-ref (deref dst) (+ offset i))
      (cast (bit-and (+ (* i 37) 13) 255) : u8))))

(define (string-eq-ok? [skew-a : i64] [skew-b : i64] [length : i64]) : bool
  (let
    [a : (Array u8 160) (make-array u8 160)]
    [b : (Array u8 160) (make-array u8 160)]
    (fill-payload! (&mut a) (+ 8 skew-a) length)
    (fill-payload! (&mut b) (+ 8 skew-b) length)
    (let
      [sa : String
        (unsafe
          (string-from-bytes
            (ptr-offset (ptr-cast (ptr-addr-of a) : (Ptr u8)) (+ 8 skew-a))
            length))]
      [sb : String
        (unsafe
          (string-from-bytes
            (ptr-offset (ptr-cast (ptr-addr-of b) : (Ptr u8)) (+ 8 skew-b))
            length))]
      (unless (string.eq (& sa) (& sb)) (return false))
      (when
        (> length 0)
        (let
          [pos (+ 8 skew-b (- length 1))]
          (set! (array-ref b pos) (bit-xor (array-ref b pos) (cast 1 : u8)))
          (when (string.eq (& sa) (& sb)) (return false))))
      true)))

(define (sha1-ok? [length : i64]) : bool
  (let
    [base : (Array u8 160) (make-array u8 160)]
    (fill-payload! (&mut base) 8 length)
    (match (sha1.git-digest (__tl_bytes-view base 8 length))
      [(GitSha1FinalizeErr _) false]
      [(GitSha1FinalizeOk expected)
        (for [skew (iterator.range 0 8)]
          (let
            [buf : (Array u8 160) (make-array u8 160)]
            (fill-payload! (&mut buf) (+ 8 skew) length)
            (match (sha1.git-digest (__tl_bytes-view buf (+ 8 skew) length))
              [(GitSha1FinalizeErr _) (return false)]
              [(GitSha1FinalizeOk got)
                (unless (sha1.digest-eq? (& got) (& expected)) (return false))
                (sha1.wipe-digest! (&mut got))
                (for [i (iterator.range 0 20)]
                  (when
                    (!= (sha1.digest-byte (& got) i) (cast 0 : u8))
                    (return false)))])))
        true])))

(define (sha256-ok? [length : i64]) : bool
  (let
    [base : (Array u8 160) (make-array u8 160)]
    (fill-payload! (&mut base) 8 length)
    (match (sha256.digest (__tl_bytes-view base 8 length))
      [(Sha256FinalizeErr _) false]
      [(Sha256FinalizeOk expected)
        (for [skew (iterator.range 0 8)]
          (let
            [buf : (Array u8 160) (make-array u8 160)]
            (fill-payload! (&mut buf) (+ 8 skew) length)
            (match (sha256.digest (__tl_bytes-view buf (+ 8 skew) length))
              [(Sha256FinalizeErr _) (return false)]
              [(Sha256FinalizeOk got)
                (unless (sha256.digest-eq? (& got) (& expected)) (return false))
                (sha256.wipe-digest! (&mut got))
                (for [i (iterator.range 0 32)]
                  (when
                    (!= (sha256.digest-byte (& got) i) (cast 0 : u8))
                    (return false)))])))
        true])))

(define (sha512-ok? [length : i64]) : bool
  (let
    [base : (Array u8 160) (make-array u8 160)]
    (fill-payload! (&mut base) 8 length)
    (match (sha512.digest (__tl_bytes-view base 8 length))
      [(Sha512FinalizeErr _) false]
      [(Sha512FinalizeOk expected)
        (for [skew (iterator.range 0 8)]
          (let
            [buf : (Array u8 160) (make-array u8 160)]
            (fill-payload! (&mut buf) (+ 8 skew) length)
            (match (sha512.digest (__tl_bytes-view buf (+ 8 skew) length))
              [(Sha512FinalizeErr _) (return false)]
              [(Sha512FinalizeOk got)
                (unless (sha512.digest-eq? (& got) (& expected)) (return false))
                (sha512.wipe-digest! (&mut got))
                (for [i (iterator.range 0 64)]
                  (when
                    (!= (sha512.digest-byte (& got) i) (cast 0 : u8))
                    (return false)))])))
        true])))

(define (hmac-ok?) : bool
  (let
    [key-text : String "0123456789abcdef0123456789abcdef"]
    (match (secret.fixed-from-bytes
      (secret.Secret32)
      (buf.str-as-bytes (& key-text)))
      [(SecretFixedErr _) false]
      [(SecretFixedOk key)
        (with
          ([live-key key secret.close-fixed])
          (let
            [base : (Array u8 160) (make-array u8 160)]
            (fill-payload! (&mut base) 8 95)
            (match (hmac.new-fixed (& live-key) (hmac.default-limits))
              [(HmacSha256NewErr _) false]
              [(HmacSha256NewOk st0)
                (with
                  ([s0 st0 hmac.close])
                  (match (hmac.update! (&mut s0) (__tl_bytes-view base 8 95))
                    [(HmacSha256Err _) false]
                    [(HmacSha256Ok)
                      (match (hmac.finalize! (&mut s0))
                        [(HmacSha256TagErr _) false]
                        [(HmacSha256TagOk expected)
                          ;; Finalizing a terminated state exercises the error-path wipe.
                          (match (hmac.finalize! (&mut s0))
                            [(HmacSha256TagOk _) (return false)]
                            [(HmacSha256TagErr _) unit])
                          (for [skew (iterator.range 0 8)]
                            (let
                              [msg : (Array u8 160) (make-array u8 160)]
                              (fill-payload! (&mut msg) (+ 8 skew) 95)
                              (match (hmac.new-fixed
                                (& live-key)
                                (hmac.default-limits))
                                [(HmacSha256NewErr _) (return false)]
                                [(HmacSha256NewOk st)
                                  (with
                                    ([s st hmac.close])
                                    (match (hmac.update!
                                      (&mut s)
                                      (__tl_bytes-view msg (+ 8 skew) 95))
                                      [(HmacSha256Err _) (return false)]
                                      [(HmacSha256Ok)
                                        (match (hmac.finalize! (&mut s))
                                          [(HmacSha256TagErr _) (return false)]
                                          [(HmacSha256TagOk got)
                                            (unless
                                              (hmac.tag-equal?
                                                (& got)
                                                (& expected))
                                              (return false))])]))])))
                          true])]))])))])))

(define (crypto-ok?) : bool
  (let
    [seed-text : String "0123456789abcdef0123456789abcdef"]
    (match (secret.fixed-from-bytes
      (secret.Secret32)
      (buf.str-as-bytes (& seed-text)))
      [(SecretFixedErr _) false]
      [(SecretFixedOk seed)
        (match (ed25519.signer-from-seed seed)
          [(Ed25519SignerErr _) false]
          [(Ed25519SignerOk signer)
            (with
              ([live-signer signer ed25519.close-signer])
              (let
                [pk (ed25519.signer-public-key (& live-signer))]
                (for [skew (iterator.range 0 8)]
                  (let
                    [msg : (Array u8 160) (make-array u8 160)]
                    (fill-payload! (&mut msg) (+ 8 skew) 47)
                    (match (ed25519.sign
                      (&mut live-signer)
                      (__tl_bytes-view msg (+ 8 skew) 47))
                      [(Ed25519SignErr _) (return false)]
                      [(Ed25519Signed sig)
                        (match (ed25519.verify
                          pk
                          (__tl_bytes-view msg (+ 8 skew) 47)
                          (__tl_bytes-view sig 0 64))
                          [(Ed25519Valid) unit]
                          [_ (return false)])])))
                (match (x25519.generate)
                  [(KeyErr _) false]
                  [(KeyOk alice)
                    (match (x25519.generate)
                      [(KeyErr _)
                        (x25519.close-ephemeral alice)
                        false]
                      [(KeyOk bob)
                        (let
                          [alice-pub (x25519.public-key (& alice))]
                          [bob-pub (x25519.public-key (& bob))]
                          (match (x25519.agree
                            alice
                            (__tl_bytes-view bob-pub 0 32))
                            [(AgreementErr _)
                              (x25519.close-ephemeral bob)
                              false]
                            [(Agreed s1)
                              (with
                                ([k1 s1 x25519.close-shared])
                                (match (x25519.agree
                                  bob
                                  (__tl_bytes-view alice-pub 0 32))
                                  [(AgreementErr _) false]
                                  [(Agreed s2)
                                    (x25519.close-shared s2)
                                    true]))]))])])))])])))

(define (main) : i64
  (for [skew (iterator.range 0 8)]
    (for [length (iterator.range 0 41)]
      (for [lead (iterator.range 0 8)]
        (unless (copies-ok? lead skew length) (return 1)))
      (unless (string-eq-ok? skew (bit-and (+ skew 3) 7) length) (return 3)))
    (for [length (iterator.range 0 21)]
      (unless (wipe-ok? skew length) (return 2))))
  (let
    [lengths : (Array i64 7) (array 0 1 63 64 65 128 137)]
    (for [i (iterator.range 0 7)]
      (let
        [len (array-ref lengths i)]
        (unless (sha1-ok? len) (return 4))
        (unless (sha256-ok? len) (return 5))
        (unless (sha512-ok? len) (return 6)))))
  (unless (hmac-ok?) (return 7))
  (unless (crypto-ok?) (return 8))
  42)