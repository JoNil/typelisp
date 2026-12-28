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
(import external_link_plan_windows as win_plan)
(import linker_coff_directive_reader as dr)
(import linker_coff_object_reader as coff_reader)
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

;; --- Windows sealed execution & COFF .drectve preflight (#7423) ---
(defenum WindowsExternalAdmit
  (WindowsExternalAdmitted win_plan.WindowsToolBinding)
  (WindowsExternalAdmitFailed String))

(define (strip-lib-suffix [name : (& s str)]) : String
  (let
    [low : String (win_plan.ascii-lower name)]
    [len : i64 (string.string-length (& low))]
    (if (and (>= len 4) (string.is-string-prefix-at (& low) ".lib" (- len 4)))
      (string.substring (& low) 0 (- len 4))
      low)))

(define (vec-contains-lib? [vec : (& v svec.Vec)] [name : (& s str)]) : bool
  (let
    [needle : String (strip-lib-suffix name)]
    (any? [i (iterator.range 0 vec.len)]
      (string.eq (& needle) (& (strip-lib-suffix (& (array-ref vec.slots i))))))))

(define (vec-contains-exact? [vec : (& v svec.Vec)] [name : (& s str)]) : bool
  (any? [i (iterator.range 0 vec.len)]
    (string.eq name (& (array-ref vec.slots i)))))

(define (drectve-record-admitted?
  [policy : (& p win_plan.WindowsDrectvePolicy)]
  [directive : (& d dr.CoffDirective)]) : bool
  (match directive
    [(dr.DefaultLib name)
      (and
        policy.allow-directives
        (vec-contains-lib? (& policy.admitted-default-libs) name))]
    [(dr.NoDefaultLibAll) policy.allow-nodefaultlib-all]
    [(dr.NoDefaultLib name)
      (vec-contains-lib? (& policy.admitted-nodefaultlibs) name)]
    [(dr.Include name) (vec-contains-exact? (& policy.admitted-includes) name)]
    [(dr.Export spec) (vec-contains-exact? (& policy.admitted-exports) spec)]
    [(dr.AlternateName from to)
      (any? [i (iterator.range 0 policy.admitted-alternatename-count)]
        (let
          [pair : (& p win_plan.WindowsDrectvePair)
            (& (array-ref policy.admitted-alternatenames i))]
          (and (string.eq from (& pair.first)) (string.eq to (& pair.second)))))]
    [(dr.FailIfMismatch key value)
      (and
        policy.allow-directives
        (any? [i (iterator.range 0 policy.admitted-mismatch-count)]
          (let
            [pair : (& p win_plan.WindowsDrectvePair)
              (& (array-ref policy.admitted-mismatches i))]
            (and
              (string.eq
                (& (win_plan.ascii-lower key))
                (& (win_plan.ascii-lower (& pair.first))))
              (string.eq
                (& (win_plan.ascii-lower value))
                (& (win_plan.ascii-lower (& pair.second))))))))]
    [(or (dr.DelayLoad _) (dr.DelayUnload) (dr.DelayNoBind)) false]))

(define (expected-directive-matches?
  [expected : (& e win_plan.WindowsExpectedObjectDirective)]
  [directive : (& d dr.CoffDirective)]) : bool
  (match directive
    [(dr.DefaultLib name)
      (and
        (= expected.kind 0)
        (string.eq
          (& (strip-lib-suffix name))
          (& (strip-lib-suffix (& expected.first)))))]
    [(dr.NoDefaultLibAll) (= expected.kind 1)]
    [(dr.NoDefaultLib name)
      (and
        (= expected.kind 2)
        (string.eq
          (& (strip-lib-suffix name))
          (& (strip-lib-suffix (& expected.first)))))]
    [(dr.Include name)
      (and (= expected.kind 3) (string.eq name (& expected.first)))]
    [(dr.Export spec)
      (and (= expected.kind 4) (string.eq spec (& expected.first)))]
    [(dr.AlternateName from to)
      (and
        (= expected.kind 5)
        (string.eq from (& expected.first))
        (string.eq to (& expected.second)))]
    [(dr.FailIfMismatch key value)
      (and
        (= expected.kind 6)
        (string.eq
          (& (win_plan.ascii-lower key))
          (& (win_plan.ascii-lower (& expected.first))))
        (string.eq
          (& (win_plan.ascii-lower value))
          (& (win_plan.ascii-lower (& expected.second)))))]
    [_ false]))

(define (profile-or-nodefaultlib-directive?
  [directive : (& d dr.CoffDirective)]) : bool
  (match directive
    [(or (dr.DefaultLib _) (dr.FailIfMismatch _ _) (dr.NoDefaultLibAll)
         (dr.NoDefaultLib _))
      true]
    [_ false]))

(define (next-expected-for-object
  [policy : (& p win_plan.WindowsDrectvePolicy)]
  [root-id : (& r str)]
  [relative : (& rel str)]
  [start : i64]) : i64
  (for [e (iterator.range start policy.expected-object-directive-count)]
    (let
      [row : (& p win_plan.WindowsExpectedObjectDirective)
        (& (array-ref policy.expected-object-directives e))]
      (when
        (and
          (string.eq (& row.root-id) root-id)
          (string.eq (& row.relative) relative))
        (return e))))
  policy.expected-object-directive-count)

(define (preflight-one-coff
  [policy : (& p win_plan.WindowsDrectvePolicy)]
  [root-id : (& r str)]
  [relative : (& rel str)]
  [host : (& h str)]) : ExternalVerify
  (match (io.try-read-file host)
    [(ErrIoBytes error)
      (ExternalStale
        (str_cat.str-cat
          "COFF .drectve preflight cannot read "
          (string.copy root-id)
          "/"
          (string.copy relative)
          ": "
          (io.error-message error)))]
    [(OkIoBytes contents)
      (let
        [raw : (__tl_dyn-array u8) (byte_buf.to-array contents)]
        [limits : coff_reader.CoffObjectLimits (coff_reader.default-limits)]
        (match (coff_reader.read (& raw) (& limits))
          [(coff_reader.Failed err)
            (ExternalStale
              (str_cat.str-cat
                "COFF .drectve preflight rejected object "
                (string.copy root-id)
                "/"
                (string.copy relative)
                ": "
                (coff_reader.describe (& err))))]
          [(coff_reader.ShortImport)
            (ExternalStale
              (str_cat.str-cat
                "COFF .drectve preflight rejected short import as object: "
                (string.copy root-id)
                "/"
                (string.copy relative)))]
          [(coff_reader.Object obj)
            (let
              [object-label : String
                (str_cat.str-cat
                  (string.copy root-id)
                  "/"
                  (string.copy relative))]
              [dlimits : dr.CoffDirectiveLimits (dr.default-limits)]
              [expected-cursor : i64
                (next-expected-for-object policy root-id relative 0)]
              [has-expected : bool
                (< expected-cursor policy.expected-object-directive-count)]
              (for [s (iterator.range 0 obj.sections.len)]
                (let
                  [sec : (& obj coff_reader.CoffSection)
                    (& (array-ref obj.sections.slots s))]
                  (when
                    (string.eq (& sec.name) ".drectve")
                    (let
                      [header : dr.CoffDirectiveSection
                        (dr.CoffDirectiveSection
                          (string.copy (& object-label))
                          (+ s 1)
                          ".drectve"
                          sec.characteristics
                          sec.relocation-count
                          sec.line-count)]
                      (match (dr.read-directives
                        (& header)
                        (& raw)
                        sec.offset
                        sec.size
                        (& dlimits))
                        [(dr.Err err) (return (ExternalStale err.message))]
                        [(dr.Ok records)
                          (for [r (iterator.range 0 records.len)]
                            (let
                              [rec : (& records dr.CoffDirectiveRecord)
                                (& (array-ref records.slots r))]
                              (unless
                                (drectve-record-admitted?
                                  policy
                                  (& rec.directive))
                                (return
                                  (ExternalStale
                                    (str_cat.str-cat
                                      "COFF .drectve preflight rejected unadmitted option in "
                                      (string.copy (& object-label))
                                      ": "
                                      (string.copy (& rec.spelling))))))
                              (when
                                has-expected
                                (let
                                  [matches-cursor : bool
                                    (and
                                      (<
                                        expected-cursor
                                        policy.expected-object-directive-count)
                                      (expected-directive-matches?
                                        (&
                                          (array-ref
                                            policy.expected-object-directives
                                            expected-cursor))
                                        (& rec.directive)))]
                                  (if matches-cursor
                                    (set!
                                      expected-cursor
                                      (next-expected-for-object
                                        policy
                                        root-id
                                        relative
                                        (+ expected-cursor 1)))
                                    (unless
                                      (profile-or-nodefaultlib-directive?
                                        (& rec.directive))
                                      (return
                                        (ExternalStale
                                          (str_cat.str-cat
                                            "COFF .drectve preflight directive disagrees with canonical manifest in "
                                            (string.copy (& object-label))
                                            ": "
                                            (string.copy (& rec.spelling)))))))))))])))))
              (when
                (< expected-cursor policy.expected-object-directive-count)
                (return
                  (ExternalStale
                    (str_cat.str-cat
                      "COFF .drectve preflight missing expected manifest directive in "
                      object-label))))
              (ExternalVerified))]))]))

(define (verify-private-empty-cwd [cwd : (& c str)]) : ExternalVerify
  (match (fs.try-read-dir cwd)
    [(ErrIoStringVector error)
      (ExternalStale
        (str_cat.str-cat
          "private working directory unavailable: "
          (io.error-message error)))]
    [(OkIoStringVector entries)
      (if (= entries.items.len 0)
        (ExternalVerified)
        (ExternalStale
          "private working directory is not empty; sealed Windows tools require an empty cwd"))]))

(define (verify-windows-tool [tool : (& t win_plan.WindowsToolBinding)]) : ExternalVerify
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

(define (windows-input-seals [step : (& s win_plan.WindowsExternalStep)]) : (__tl_dyn-array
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

;: Revalidate private empty cwd, tool identity, every rooted input beneath its
;: bound root, and every input COFF object's `.drectve` section before spawn.
(define (verify-windows [step : (& s win_plan.WindowsExternalStep)]) : ExternalVerify
  (match (verify-private-empty-cwd (& step.cwd))
    [(ExternalStale why) (return (ExternalStale why))]
    [_ unit])
  (unless
    step.tool-rooted
    (match (verify-windows-tool (& step.tool))
      [(ExternalStale why) (return (ExternalStale why))]
      [_ unit]))
  (let
    [bindings : rv.ToolchainRootBindings
      (rv.ToolchainRootBindings
        rv.bindings-version
        (rv.copy-roots (& step.roots)))]
    [seals : (__tl_dyn-array rv.ToolchainFileSeal) (windows-input-seals step)]
    (match (rv.revalidate (& bindings) (& seals) false rv.max-total-bytes)
      [(rv.InventoryRejected why)
        (return
          (ExternalStale (str_cat.str-cat "input " (rv.rejection-text (& why)))))]
      [_ unit]))
  (for [i (iterator.range 0 step.input-count)]
    (let
      [seal : (& s rv.ToolchainFileSeal) (& (array-ref step.inputs i))]
      (match seal.shape
        [(rv.CoffFile)
          (let
            [bound : (Tuple bool String)
              (win_plan.root-host (& step.roots) (& seal.root-id))]
            (unless
              (tuple-ref bound 0)
              (return
                (ExternalStale
                  (str_cat.str-cat
                    "missing root binding for COFF object "
                    (string.copy (& seal.root-id))))))
            (let
              [host : String
                (win_plan.join-host-path
                  (& (tuple-ref bound 1))
                  (& seal.relative)
                  (& step.path-mode))]
              (match (preflight-one-coff
                (& step.drectve)
                (& seal.root-id)
                (& seal.relative)
                (& host))
                [(ExternalStale why) (return (ExternalStale why))]
                [_ unit])))]
        [_ unit])))
  (ExternalVerified))

;: Seal a Windows tool by its explicit closed flavor and absolute host path.
(define (bind-windows-tool
  [flavor : win_plan.WindowsToolFlavor]
  [path : (& path str)]
  [mode : win_plan.WindowsPathMode]
  [seal? : bool]) : WindowsExternalAdmit
  (when
    (not (win_plan.safe-host-path? path (& mode)))
    (return
      (WindowsExternalAdmitFailed
        (str_cat.str-cat
          "Windows tool '"
          (string.copy path)
          "' is not a safe absolute path"))))
  (let
    [digest : FileDigest
      (if seal?
        (digest-tool path)
        (failed-digest ""))]
    (if (string.eq (& digest.error) "")
      (WindowsExternalAdmitted
        (win_plan.WindowsToolBinding
          flavor
          (win_plan.normalize-host-path path (& mode))
          (n.ExactContent (n.ContentIdentity (cast 1 : u32) digest.sha256))))
      (WindowsExternalAdmitFailed
        (str_cat.str-cat (string.copy path) ": " digest.error)))))

(define (admit-windows-tool
  [flavor : win_plan.WindowsToolFlavor]
  [path : (& path str)]
  [mode : win_plan.WindowsPathMode]) : WindowsExternalAdmit
  (bind-windows-tool flavor path mode true))

;: The exact process command for a planned Windows external step: exact argv
;: (#7565), exact child environment (#7547), and explicit private empty cwd.
(define (command-windows [step : (& s win_plan.WindowsExternalStep)]) : process.ProcessCommand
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
    (process.command-with-cwd
      (process.command-with-exact-env-list
        (process.command
          (string.copy (& step.tool.host-path))
          (process.args-from-string-vec (& step.argv)))
        env)
      (string.copy (& step.cwd)))))