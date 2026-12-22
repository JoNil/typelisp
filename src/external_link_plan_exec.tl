;# Check and command external tool plans on GNU/Linux. Immediately before the
;# spawn, every bound tool is rehashed against its sealed identity (unless it
;# was sealed in the same call) and every input is revalidated beneath its
;# logical root binding by `toolchain_profile_revalidate`: no symlink or `..`
;# escape, its ELF/archive head, and its full digest when the plan names one.
;# Any mismatch is stale and nothing is spawned. The child gets exactly the
;# plan's environment rows.
;#
;# A tool the profile has a row for is revalidated beneath its root with the
;# inputs; any other tool is configured by absolute path and hashed as execve
;# resolves it, symlinks included. The tool then reopens every path itself,
;# so this is a check immediately before use, not sealing through use.
(import external_link_plan as plan)
(import native_link_facts as nlf)
(import native_link_lower as lower)
(import native_link_manifest_types as n)
(import native_link_manifest_profiles as profiles)
(import toolchain_profile_revalidate as rv)
(import stdlib.byte_buf)
(import stdlib.clone)
(import stdlib.crypto_sha256 as sha)
(import stdlib.fs)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.process)
(import stdlib.string)
(import stdlib.str_cat)
(import stdlib.vector)
(import (vector.vector String) as svec)

(defenum ExternalVerify
  (ExternalVerified)
  (ExternalStale String))

(defenum ExternalAdmit
  (ExternalAdmitted plan.ExternalToolBinding)
  (ExternalAdmitFailed String))

(defstruct FileDigest
  (error String)
  (sha256 (Array u8 32)))

(define (failed-digest [error : String]) : FileDigest
  (FileDigest error (make-array u8 32)))

;: Tools are hashed through their absolute path, as execve resolves it.
(define (digest-tool [path : (& path str)]) : FileDigest
  (match (io.try-read-file path)
    [(ErrIoBytes error)
      (failed-digest
        (str_cat.str-cat "cannot read tool: " (io.error-message error)))]
    [(OkIoBytes contents)
      (let
        [digest : FileDigest (failed-digest "")]
        [state : sha.Sha256State (sha.new)]
        (match (sha.update! (&mut state) (byte_buf.as-bytes (& contents)))
          [(sha.Sha256UpdateOk)
            (match (sha.finalize! (&mut state))
              [(sha.Sha256FinalizeOk value)
                (set! digest.sha256 (sha.digest-bytes (& value)))]
              [_ (set! digest.error "digest failed")])]
          [_ (set! digest.error "digest failed")])
        digest)]))

(define (same-content?
  [expected : (& e n.ExpectedContent)]
  [digest : (& d FileDigest)]) : bool
  (match expected
    [(n.UnspecifiedContent) true]
    [(n.ExactContent identity)
      (and
        (= identity.algorithm-version (cast 1 : u32))
        (all? [i (iterator.range 0 32)]
          (= (array-ref identity.sha256 i) (array-ref digest.sha256 i))))]))

(define (verify-tool [tool : (& t plan.ExternalToolBinding)]) : ExternalVerify
  (let
    [digest : FileDigest (digest-tool (& tool.host-path))]
    (cond
      [(not (string.eq (& digest.error) ""))
        (ExternalStale
          (str_cat.str-cat (string.copy (& tool.host-path)) ": " digest.error))]
      [(not (same-content? (& tool.content) (& digest)))
        (ExternalStale
          (str_cat.str-cat
            (string.copy (& tool.host-path))
            ": tool bytes differ from the sealed identity"))]
      [else (ExternalVerified)])))

;; The plan's roots as revalidation bindings; a root given relative to the
;; working directory is anchored there.
(define (input-bindings [step : (& s plan.ExternalStep)]) : rv.ToolchainRootBindings
  (let
    [count : i64 (array-length (& step.roots))]
    [roots : (__tl_dyn-array n.NativeRootBinding)
      (__tl_make-array n.NativeRootBinding count)]
    [cwd : String (fs.current-dir)]
    (for [i (iterator.range 0 count)]
      (let
        [root : (& s n.NativeRootBinding) (& (array-ref step.roots i))]
        (set!
          (array-ref roots i)
          (n.NativeRootBinding
            (string.copy (& root.root-id))
            (if (string.is-string-prefix-at (& root.host-path) "/" 0)
              (string.copy (& root.host-path))
              (plan.join-host (& cwd) (& root.host-path)))))))
    (rv.ToolchainRootBindings rv.bindings-version roots)))

(define (input-seals [step : (& s plan.ExternalStep)]) : (__tl_dyn-array
    rv.ToolchainFileSeal)
  (let
    [seals : (__tl_dyn-array rv.ToolchainFileSeal)
      (__tl_make-array rv.ToolchainFileSeal step.input-count)]
    (for [i (iterator.range 0 step.input-count)]
      (let
        [seal : (& s rv.ToolchainFileSeal) (& (array-ref step.inputs i))]
        (set!
          (array-ref seals i)
          (rv.ToolchainFileSeal
            (string.copy (& seal.root-id))
            (string.copy (& seal.relative))
            (clone.deep seal.shape)
            seal.size
            (clone.deep seal.content)))))
    seals))

;: Recheck the helpers and inputs of `step`, which hold the tool's rooted
;: seal when a profile row names it. The tool is not rehashed by path: for a
;: tool `admit-tool` sealed in the same call, that would check it against itself.
(define (verify-inputs [step : (& s plan.ExternalStep)]) : ExternalVerify
  (for [i (iterator.range 0 (array-length (& step.helpers)))]
    (match (verify-tool (& (array-ref step.helpers i)))
      [(ExternalStale why) (return (ExternalStale why))]
      [_ unit]))
  (match (rv.revalidate
    (& (input-bindings step))
    (& (input-seals step))
    false
    rv.max-total-bytes)
    [(rv.InventoryRejected why)
      (ExternalStale (str_cat.str-cat "input " (rv.rejection-text (& why))))]
    [_ (ExternalVerified)]))

;: Recheck every tool and input of `step`. Nothing is spawned here.
(define (verify [step : (& s plan.ExternalStep)]) : ExternalVerify
  (if step.tool-rooted
    (verify-inputs step)
    (match (verify-tool (& step.tool))
      [(ExternalStale why) (ExternalStale why)]
      [_ (verify-inputs step)])))

;: Bind a configured tool by its absolute path. With `seal?` it is sealed by
;: its current bytes; without, it is never read and carries a zero identity
;: that nothing checks, for a rendering that is never run.
(define (bind-tool
  [flavor : plan.ExternalToolFlavor]
  [path : (& path str)]
  [seal? : bool]) : ExternalAdmit
  (when
    (not (string.is-string-prefix-at path "/" 0))
    (return
      (ExternalAdmitFailed
        (str_cat.str-cat
          "tool '"
          (string.copy path)
          "' is not an absolute path"))))
  (let
    [digest : FileDigest
      (if seal?
        (digest-tool path)
        (failed-digest ""))]
    (if (string.eq (& digest.error) "")
      (ExternalAdmitted
        (plan.ExternalToolBinding
          flavor
          (string.copy path)
          (n.ExactContent (n.ContentIdentity (cast 1 : u32) digest.sha256))))
      (ExternalAdmitFailed
        (str_cat.str-cat (string.copy path) ": " digest.error)))))

;: Seal a configured tool by its current bytes. The path must be absolute.
(define (admit-tool [flavor : plan.ExternalToolFlavor] [path : (& path str)]) : ExternalAdmit
  (bind-tool flavor path true))

;: The process command for `step`: argv as planned and exactly its env rows.
(define (command [step : (& s plan.ExternalStep)]) : process.ProcessCommand
  (let
    [env : process.ProcessEnvList (process.env-empty)]
    [i : i64 (- (array-length (& step.env)) 1)]
    (while (>= i 0)
      (set!
        env
        (process.env-cons
          (string.copy (& (array-ref step.env i).name))
          (string.copy (& (array-ref step.env i).value))
          env))
      (set! i (- i 1)))
    (process.command-with-exact-env-list
      (process.command
        (string.copy (& step.tool.host-path))
        (process.args-from-string-vec (& step.argv)))
      env)))

(defenum ExternalHostCommand
  (ExternalHostReady process.ProcessCommand)
  (ExternalHostRejected String))

;: The freestanding GNU/Linux link command of a source or package build:
;: `facts` lowered to a manifest under the compiler-owned freestanding
;: profile. The configured env rows are the child's whole environment. With
;: `verify?` the command is to be spawned: the inputs are rechecked, and a
;: linker `pinned` to a selected profile's row is hashed and compared with
;: that row, any other sealed by its bytes. Without, it is for a build
;: transcript: nothing is read, and it must never be spawned.
(define (freestanding-command
  [linker : (& t str)]
  [env : (& v process.ProcessEnvList)]
  [object : (& o str)]
  [facts : (& f nlf.NativeLinkFacts)]
  [output : (& out str)]
  [verify? : bool]
  [pinned : (& p n.ExpectedContent)]) : ExternalHostCommand
  (let
    [rows : (__tl_dyn-array plan.ExternalEnvRow)
      (__tl_make-array plan.ExternalEnvRow (process.env-count env))]
    [base : String (fs.basename linker)]
    [lowered : lower.Lowered
      (match (lower.lower
        facts
        (profiles.freestanding-profile (n.LinuxX86_64))
        (n.FreestandingStaticExecutable)
        (& (__tl_make-array (string.copy object))))
        [(Ok value) value]
        [(Err why) (return (ExternalHostRejected why))])]
    (for [i (iterator.range 0 (process.env-count env))]
      (set!
        (array-ref rows i)
        (plan.ExternalEnvRow
          (process.env-name-ref env i)
          (process.env-value-ref env i))))
    (let
      [flavor : plan.ExternalToolFlavor
        (if (or (string.eq (& base) "ld.lld") (string.eq (& base) "lld"))
          (plan.LldElf)
          (plan.GnuLd))]
      [tool : plan.ExternalToolBinding
        (match pinned
          [(n.ExactContent identity)
            (plan.ExternalToolBinding
              flavor
              (string.copy linker)
              (n.ExactContent
                (n.ContentIdentity identity.algorithm-version identity.sha256)))]
          [(n.UnspecifiedContent)
            (match (bind-tool flavor linker verify?)
              [(ExternalAdmitted binding) binding]
              [(ExternalAdmitFailed why) (return (ExternalHostRejected why))])])]
      [request : plan.ExternalLinkRequest
        (plan.ExternalLinkRequest
          lowered.input
          lowered.roots
          tool
          (__tl_make-array plan.ExternalToolBinding 0)
          rows
          (string.copy output)
          true)]
      (match (plan.render (& request))
        [(plan.ExternalRejected why)
          (ExternalHostRejected (plan.rejection-text (& why)))]
        [(plan.ExternalPlanned step)
          (match (if verify?
            (match pinned
              [(n.ExactContent _) (verify (& step))]
              [(n.UnspecifiedContent) (verify-inputs (& step))])
            (ExternalVerified))
            [(ExternalStale why) (ExternalHostRejected why)]
            [_ (ExternalHostReady (command (& step)))])]))))