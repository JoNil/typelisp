;# Decode a canonical toolchain profile record (the frame an importer admits,
;# `codec.encode-profile-record`) or manifest record (`records`). The
;# decode-only instantiations live here, apart from the encoders, and share the
;# decoders of the structs both hold. A record decodes only when its
;# re-encoding is byte-identical.
(import native_link_manifest_types as n)
(import native_link_manifest_binary as binary)
(import native_link_manifest_binary_reader as reader)
(import native_link_manifest_codec as codec)
(import native_link_manifest_decoder as decoder)
(import native_link_manifest_records as records)
(import stdlib.string)

(decoder.struct-decoder n.ContentIdentity)

(decoder.struct-decoder n.RuntimeVersion)

(decoder.struct-decoder n.SourceSpan)

(decoder.struct-decoder n.NativePathRef)

(decoder.struct-decoder n.LogicalRoot)

(decoder.struct-decoder n.ProfileFile)

(decoder.struct-decoder n.ProfileInput)

(decoder.struct-decoder n.ProfileTool)

(decoder.struct-decoder n.ProfileSearchRoot)

(decoder.struct-decoder n.WindowsImagePolicy)

(decoder.struct-decoder n.SystemImport)

(decoder.struct-decoder n.DebugPolicy)

(decoder.struct-decoder n.CapabilityRow)

(decoder.struct-decoder n.HardeningRow)

(decoder.struct-decoder n.NativeToolchainProfile)

(defenum NativeProfileResult
  (NativeProfile n.NativeToolchainProfile)
  (NativeProfileFailed codec.NativeCodecError))

(define (decode-profile-record
  [data : (& b (__tl_dyn-array u8))]
  [limits : (& l binary.Limits)]) : NativeProfileResult
  (match (reader.decode data (binary.ProfileDocument) limits)
    [(reader.DecodeFailed error) (NativeProfileFailed (codec.WireError error))]
    [(reader.Decoded tree)
      (let
        [failure : decoder.Failure (decoder.Failure "")]
        [value : n.NativeToolchainProfile
          (decode-NativeToolchainProfile tree (&mut failure))]
        (if (string.eq (& failure.why) "")
          (match (codec.encode-profile-record (& value) limits)
            [(codec.NativeEncodeFailed why) (NativeProfileFailed why)]
            [(codec.NativeBytes canonical)
              (if (codec.bytes-equal? data (& canonical))
                (NativeProfile value)
                (NativeProfileFailed (codec.NonCanonicalRecord)))])
          (NativeProfileFailed (codec.SchemaError failure.why))))]))

(decoder.struct-decoder n.ProfileIdentity)

(decoder.struct-decoder n.NativeSectionAttributes)

(decoder.struct-decoder n.NativeExport)

(decoder.struct-decoder n.ExternalCompatibilityArg)

(decoder.struct-decoder n.NativeLinkEvent)

(decoder.struct-decoder n.NativeLinkManifest)

(defenum NativeManifestResult
  (NativeManifest n.NativeLinkManifest)
  (NativeManifestFailed codec.NativeCodecError))

(define (decode-manifest-record
  [data : (& b (__tl_dyn-array u8))]
  [limits : (& l binary.Limits)]) : NativeManifestResult
  (match (reader.decode data (binary.ManifestDocument) limits)
    [(reader.DecodeFailed error) (NativeManifestFailed (codec.WireError error))]
    [(reader.Decoded tree)
      (let
        [failure : decoder.Failure (decoder.Failure "")]
        [value : n.NativeLinkManifest
          (decode-NativeLinkManifest tree (&mut failure))]
        (if (string.eq (& failure.why) "")
          (match (records.encode-manifest-record (& value) limits)
            [(codec.NativeEncodeFailed why) (NativeManifestFailed why)]
            [(codec.NativeBytes canonical)
              (if (codec.bytes-equal? data (& canonical))
                (NativeManifest value)
                (NativeManifestFailed (codec.NonCanonicalRecord)))])
          (NativeManifestFailed (codec.SchemaError failure.why))))]))