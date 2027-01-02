;# Revalidate the files a sealed native-toolchain profile or link plan names
;# (#7508). A row names a logical root id and a normalized relative path;
;# machine-local `ToolchainRootBindings` map each id to an absolute root that
;# never enters canonical profile bytes. Every use opens the bound root, walks
;# the path one component at a time through retained directory descriptors (no
;# lexical `..`, empty or NUL components), snapshots the acquired regular
;# file, streams it through one reusable buffer into SHA-256 to a confirmed end
;# of file, and compares shape, size and digest. On Linux symlinks are followed
;# with kernel-bounded depth (both relative links inside the root and links to
;# elsewhere on the host, such as alternatives or merged-usr layouts), while
;# dangling links, symlink loops, non-regular nodes (FIFOs, sockets, devices,
;# directories where a file is expected), non-directories where a directory is
;# expected, and files changed during read/hash are rejected. On Windows every
;# component continues to use the no-follow rooted walk. The result is a typed
;# inventory, or the first failing row named by logical root and relative
;# path: local roots never appear in a diagnostic.
;#
;# Limits: the files are closed on return and a spawned tool reopens their
;# paths, so this is a check immediately before use, not sealing through use;
;# and equal sizes and snapshots show the file was not replaced or resized
;# while it was read, not that its bytes cannot change afterward.
(import native_link_manifest_core as core)
(import native_link_manifest_types as n)
(import stdlib.byte_buf)
(import stdlib.clone)
(import stdlib.crypto_sha256 as sha)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.str_cat)
(cfg (not windows) (import stdlib.io))
(cfg windows (import stdlib.fs_rooted_windows as wx))

(define bindings-version : u32
  (cast 1 : u32))
(define max-rows : i64
  4096)
(define max-path-bytes : i64
  4096)
(define max-components : i64
  64)
(define max-file-bytes : i64
  4294967296)
(define max-total-bytes : i64
  17179869184)
(define buffer-bytes : i64
  65536)
(define head-bytes : i64
  20)

;: Machine-local operational bindings from logical root id to absolute root.
(defstruct ToolchainRootBindings
  (version u32)
  (roots (__tl_dyn-array n.NativeRootBinding)))

;: The file kind a row requires, checked from its leading bytes. A
;: `DirectoryNode` row names a real directory (a default library search
;: root): every component, the leaf included, is reopened as a directory and
;: nothing is read; an empty relative path names the bound root itself.
(defenum FileShape
  (ElfFile)
  (CoffFile)
  (HostExecutable)
  (ArchiveFile)
  (AnyFile)
  (DirectoryNode))

(define (directory? [shape : (& FileShape)]) : bool
  (match shape
    [(DirectoryNode) true]
    [_ false]))

;: One declared file. `size` is -1 when the row declares none.
(defstruct ToolchainFileSeal
  (root-id String)
  (relative String)
  (shape FileShape)
  (size i64)
  (content n.ExpectedContent))

;: What one use observed. `sha256` is meaningful only when `hashed`.
(defstruct ToolchainFileObservation
  (size i64)
  (hashed bool)
  (sha256 (Array u8 32))
  (head (Array u8 20))
  (head-length i64))

;: `EscapesRoot` is a symlink loop (or mount crossing / Windows symlinked
;: leaf); `UnexpectedNode` a FIFO, device, socket, setuid/setgid/sticky file,
;: or directory where a file is declared, or a path component that is not a
;: directory (on Windows, a symlinked one included).
(defenum RevalidateReason
  (UnsupportedBindings)
  (InvalidBinding)
  (DuplicateBinding)
  (MissingBinding)
  (InvalidPath)
  (LimitExceeded)
  (RootUnavailable)
  (MissingFile)
  (EscapesRoot)
  (UnexpectedNode)
  (WrongShape)
  (WrongSize)
  (WrongDigest)
  (ChangedDuringUse)
  (ReadFailed))

;: `row` is -1 for a binding failure, which names the binding's id.
(defstruct RevalidateRejection
  (row i64)
  (root-id String)
  (relative String)
  (reason RevalidateReason))

(defenum ToolchainInventory
  (InventoryAdmitted (__tl_dyn-array ToolchainFileObservation))
  (InventoryRejected RevalidateRejection))

(defenum Acquired
  (AcquiredFile ToolchainFileObservation)
  (AcquireFailed RevalidateReason))

(define (reason-name [reason : (& RevalidateReason)]) : String
  (match reason
    [(UnsupportedBindings) "unsupported-bindings-version"]
    [(InvalidBinding) "invalid-binding"]
    [(DuplicateBinding) "duplicate-binding"]
    [(MissingBinding) "missing-binding"]
    [(InvalidPath) "invalid-path"]
    [(LimitExceeded) "limit-exceeded"]
    [(RootUnavailable) "root-unavailable"]
    [(MissingFile) "missing-file"]
    [(EscapesRoot) "escapes-root"]
    [(UnexpectedNode) "unexpected-node"]
    [(WrongShape) "wrong-kind"]
    [(WrongSize) "wrong-size"]
    [(WrongDigest) "wrong-digest"]
    [(ChangedDuringUse) "changed-during-use"]
    [(ReadFailed) "read-failed"]))

;: `row N root/relative: reason`, without the local root.
(define (rejection-text [rejection : (& RevalidateRejection)]) : String
  (str_cat.str-cat
    "row "
    (string.int->string rejection.row)
    " "
    (string.copy (& rejection.root-id))
    "/"
    (string.copy (& rejection.relative))
    ": "
    (reason-name (& rejection.reason))))

(define (reject
  [row : i64]
  [root-id : (& str)]
  [relative : (& str)]
  [reason : RevalidateReason]) : ToolchainInventory
  (InventoryRejected
    (RevalidateRejection
      row
      (string.copy root-id)
      (string.copy relative)
      reason)))

(define (absolute-root? [path : (& str)]) : bool
  (and
    (core.name? path)
    (cfg
      windows
      (or
        (string.is-string-prefix-at path "\\\\" 0)
        (and
          (>= (string.string-length path) 3)
          (= (string.string-ref path 1) ':')
          (or
            (= (string.string-ref path 2) '\\')
            (= (string.string-ref path 2) '/'))))
      (string.is-string-prefix-at path "/" 0))))

(define (copy-roots [roots : (& roots (__tl_dyn-array n.NativeRootBinding))]) : (__tl_dyn-array
    n.NativeRootBinding)
  (let
    [out : (__tl_dyn-array n.NativeRootBinding)
      (__tl_make-array n.NativeRootBinding (array-length roots))]
    (for [i (iterator.range 0 (array-length roots))]
      (set!
        (array-ref out i)
        (n.NativeRootBinding
          (string.copy (& (array-ref (deref roots) i).root-id))
          (string.copy (& (array-ref (deref roots) i).host-path)))))
    out))

(define (bound-root [bindings : (& b ToolchainRootBindings)] [id : (& str)]) : i64
  (for [i (iterator.range 0 (array-length (& bindings.roots)))]
    (when (string.eq id (& (array-ref bindings.roots i).root-id)) (return i)))
  -1)

(define (component-count [relative : (& str)]) : i64
  (let
    [count : i64 1]
    (for [i (iterator.range 0 (string.string-length relative))]
      (when (= (string.string-ref relative i) '/') (+= count 1)))
    count))

;: Check every binding and row before any filesystem access.
(define (validate
  [bindings : (& b ToolchainRootBindings)]
  [seals : (& s (__tl_dyn-array ToolchainFileSeal))]) : ToolchainInventory
  (when
    (!= bindings.version bindings-version)
    (return (reject -1 "" "" (UnsupportedBindings))))
  (when
    (or
      (> (array-length (& bindings.roots)) max-rows)
      (> (array-length seals) max-rows))
    (return (reject -1 "" "" (LimitExceeded))))
  (for [i (iterator.range 0 (array-length (& bindings.roots)))]
    (let
      [root : (& b n.NativeRootBinding) (& (array-ref bindings.roots i))]
      (when
        (or
          (not (core.id? (& root.root-id)))
          (not (absolute-root? (& root.host-path))))
        (return (reject -1 (& root.root-id) "" (InvalidBinding))))
      (when
        (< (bound-root bindings (& root.root-id)) i)
        (return (reject -1 (& root.root-id) "" (DuplicateBinding))))))
  (for [i (iterator.range 0 (array-length seals))]
    (let
      [seal : (& s ToolchainFileSeal) (& (array-ref (deref seals) i))]
      (cond
        [(< (bound-root bindings (& seal.root-id)) 0)
          (return
            (reject i (& seal.root-id) (& seal.relative) (MissingBinding)))]
        [(not
            (or
              (core.relative? (& seal.relative))
              (and
                (directory? (& seal.shape))
                (= (string.string-length (& seal.relative)) 0))))
          (return (reject i (& seal.root-id) (& seal.relative) (InvalidPath)))]
        [(or
            (> (string.string-length (& seal.relative)) max-path-bytes)
            (> (component-count (& seal.relative)) max-components)
            (> seal.size max-file-bytes))
          (return (reject i (& seal.root-id) (& seal.relative) (LimitExceeded)))]
        [else unit])))
  (InventoryAdmitted (__tl_make-array ToolchainFileObservation 0)))

(define (empty-observation) : ToolchainFileObservation
  (ToolchainFileObservation 0 false (make-array u8 32) (make-array u8 20) 0))

;; A file larger than its row may read is never read: its size alone fails.
(define (oversize [length : i64]) : ToolchainFileObservation
  (let
    [observed : ToolchainFileObservation (empty-observation)]
    (set! observed.size length)
    observed))

;: Fold the first `count` bytes of `buffer` into the observation; the head
;: keeps the leading bytes.
(define (absorb!
  [observed : (&mut o ToolchainFileObservation)]
  [state : (&mut st sha.Sha256State)]
  [buffer : (&mut b bytes)]
  [count : i64]) : bool
  (let
    [data : (&mut b bytes) (byte_buf.bytes-mut-slice-view buffer 0 count)]
    (for [i
      (iterator.range
        0
        (if (< count (- head-bytes observed.head-length))
          count
          (- head-bytes observed.head-length)))]
      (set!
        (array-ref observed.head observed.head-length)
        (byte_buf.bytes-mut-ref data i))
      (+= observed.head-length 1))
    (+= observed.size count)
    (or
      (not observed.hashed)
      (match (sha.update! state data)
        [(sha.Sha256UpdateOk) true]
        [_ false]))))

(define (finish-hash!
  [observed : (&mut o ToolchainFileObservation)]
  [state : (&mut st sha.Sha256State)]) : bool
  (or
    (not observed.hashed)
    (match (sha.finalize! state)
      [(sha.Sha256FinalizeOk value)
        (set! observed.sha256 (sha.digest-bytes (& value)))
        true]
      [_ false])))

;: Bytes to request next: the whole buffer while hashing, else the head.
(define (request [observed : (& o ToolchainFileObservation)]) : i64
  (if observed.hashed
    buffer-bytes
    (- head-bytes observed.head-length)))

;: Stop a hash past `limit`; a head-only read stops once the head is full.
(define (stream-done? [observed : (& o ToolchainFileObservation)] [limit : i64]) : bool
  (if observed.hashed
    (> observed.size limit)
    (>= observed.head-length head-bytes)))

(cfg
  (not windows)
  (define linux-syscall-read : i64
    0))
(cfg
  (not windows)
  (define linux-syscall-close : i64
    3))
(cfg
  (not windows)
  (define linux-syscall-fstat : i64
    5))
(cfg
  (not windows)
  (define linux-syscall-openat : i64
    257))
(cfg
  (not windows)
  (define linux-at-fdcwd : i64
    -100))
(cfg
  (not windows)
  (define linux-o-noctty : i64
    256))
(cfg
  (not windows)
  (define linux-o-nonblock : i64
    2048))
(cfg
  (not windows)
  (define linux-o-directory : i64
    65536))
(cfg
  (not windows)
  (define linux-o-cloexec : i64
    524288))
(cfg
  (not windows)
  (define linux-o-path : i64
    2097152))
(cfg
  (not windows)
  (define linux-dir-open-flags : i64
    (bit-or linux-o-directory linux-o-cloexec)))
(cfg
  (not windows)
  (define linux-path-open-flags : i64
    (bit-or linux-o-path linux-o-cloexec)))
(cfg
  (not windows)
  (define linux-file-open-flags : i64
    (bit-or linux-o-nonblock (bit-or linux-o-noctty linux-o-cloexec))))
(cfg
  (not windows)
  (define linux-stat-kind-mask : i64
    61440))
(cfg
  (not windows)
  (define linux-stat-regular-mode : i64
    32768))
(cfg
  (not windows)
  (define linux-stat-directory-mode : i64
    16384))
(cfg
  (not windows)
  (define linux-special-mode-mask : i64
    3584))
(cfg
  (not windows)
  (define linux-component-max-bytes : i64
    255))

(cfg
  (not windows)
  (defstruct LinuxStat
    (status i64)
    (device u64)
    (inode u64)
    (links u64)
    (owner u32)
    (group u32)
    (mode i64)
    (size i64)))

(cfg
  (not windows)
  (define (linux-errno-reason [raw : i64]) : RevalidateReason
    (let
      [code : i64
        (if (< raw 0)
          (- 0 raw)
          raw)]
      (cond
        [(= code 2) (MissingFile)]
        [(or (= code 18) (= code 40)) (EscapesRoot)]
        [(or
            (= code 6)
            (= code 20)
            (= code 21)
            (= code 22)
            (= code 38)
            (= code 95))
          (UnexpectedNode)]
        [(= code 36) (InvalidPath)]
        [else (ReadFailed)]))))

(cfg
  (not windows)
  (define (linux-component-valid? [name : (& str)]) : bool
    (let
      [len : i64 (string.string-length name)]
      (and
        (> len 0)
        (<= len linux-component-max-bytes)
        (< (string.index-of-byte name 0 (cast 0 : u8)) 0)
        (< (string.index-of-byte name 0 (cast '/' : u8)) 0)
        (not (string.eq name "."))
        (not (string.eq name ".."))))))

(cfg
  (not windows)
  (define (linux-close-once [fd : i64]) : unit
    (unsafe
      (let
        [_ (syscall linux-syscall-close fd)]
        unit))))

(cfg
  (not windows)
  (define (linux-openat [dir : i64] [path : (& str)] [flags : i64]) : i64
    (let
      [cpath : (__tl_dyn-array u8) (io.c-string path)]
      [raw : i64 -4]
      (while (= raw -4)
        (set!
          raw
          (unsafe
            (syscall
              linux-syscall-openat
              dir
              (io.linux-ptr-arg (ptr-cast (__tl_array-data cpath) : (Ptr u8)))
              flags
              0))))
      raw)))

(cfg
  (not windows)
  (define (linux-fstat [fd : i64]) : LinuxStat
    (let
      [buf : (Array u64 20) (make-array u64 20)]
      [statbuf : (MutPtr u8)
        (unsafe
          (ptr-cast (__tl_array-data buf) : (MutPtr u8)))]
      [raw : i64 -4]
      (while (= raw -4)
        (set!
          raw
          (unsafe
            (syscall
              linux-syscall-fstat
              fd
              (io.linux-ptr-arg (ptr-cast statbuf : (Ptr u8)))))))
      (if (< raw 0)
        (LinuxStat
          raw
          (cast 0 : u64)
          (cast 0 : u64)
          (cast 0 : u64)
          (cast 0 : u32)
          (cast 0 : u32)
          0
          0)
        (unsafe
          (LinuxStat
            0
            (ptr-read (ptr-cast (ptr-offset statbuf 0) : (Ptr u64)))
            (ptr-read (ptr-cast (ptr-offset statbuf 8) : (Ptr u64)))
            (ptr-read (ptr-cast (ptr-offset statbuf 16) : (Ptr u64)))
            (ptr-read (ptr-cast (ptr-offset statbuf 28) : (Ptr u32)))
            (ptr-read (ptr-cast (ptr-offset statbuf 32) : (Ptr u32)))
            (cast
              (ptr-read (ptr-cast (ptr-offset statbuf 24) : (Ptr u32)))
              : i64)
            (ptr-read (ptr-cast (ptr-offset statbuf 48) : (Ptr i64)))))))))

(cfg
  (not windows)
  (define (same-linux-stat? [a : (& LinuxStat)] [b : (& LinuxStat)]) : bool
    (and
      (= a.status 0)
      (= b.status 0)
      (= a.device b.device)
      (= a.inode b.inode)
      (= a.links b.links)
      (= a.owner b.owner)
      (= a.group b.group)
      (= a.mode b.mode)
      (= a.size b.size))))

(cfg
  (not windows)
  (define (regular-linux-stat? [st : (& LinuxStat)]) : bool
    (and
      (= (bit-and st.mode linux-stat-kind-mask) linux-stat-regular-mode)
      (= (bit-and st.mode linux-special-mode-mask) 0))))

(cfg
  (not windows)
  (define (linux-read-once [fd : i64] [buffer : (&mut bytes)] [count : i64]) : i64
    (let
      [raw : i64 -4]
      (while (= raw -4)
        (set!
          raw
          (unsafe
            (syscall
              linux-syscall-read
              fd
              (io.linux-ptr-arg
                (ptr-cast (byte_buf.bytes-mut-data buffer) : (Ptr u8)))
              count))))
      raw)))

(cfg
  (not windows)
  (define (stream-linux!
    [fd : i64]
    [buffer : (&mut bytes)]
    [hash? : bool]
    [limit : i64]) : Acquired
    (let
      [observed : ToolchainFileObservation (empty-observation)]
      [state : sha.Sha256State (sha.new)]
      (set! observed.hashed hash?)
      (while (not (stream-done? (& observed) limit))
        (let
          [count : i64 (linux-read-once fd buffer (request (& observed)))]
          (cond
            [(< count 0) (return (AcquireFailed (linux-errno-reason count)))]
            [(= count 0) (break)]
            [(not (absorb! (&mut observed) (&mut state) buffer count))
              (return (AcquireFailed (ReadFailed)))]
            [else unit])))
      (if (finish-hash! (&mut observed) (&mut state))
        (AcquiredFile observed)
        (AcquireFailed (ReadFailed))))))

;; Probe `name` beneath `dir` with `O_PATH` (follows symlinks with bounded
;; depth without opening FIFOs, sockets or devices).
(cfg
  (not windows)
  (define (linux-probe-leaf [dir : i64] [name : (& str)]) : LinuxStat
    (let
      [fd : i64 (linux-openat dir name linux-path-open-flags)]
      (when
        (< fd 0)
        (return
          (LinuxStat
            fd
            (cast 0 : u64)
            (cast 0 : u64)
            (cast 0 : u64)
            (cast 0 : u32)
            (cast 0 : u32)
            0
            0)))
      (let
        [st : LinuxStat (linux-fstat fd)]
        (linux-close-once fd)
        st))))

;; Acquire the leaf beneath `dir`, following symlinks with kernel-bounded
;; depth. Probe with `O_PATH` first so devices/FIFOs/sockets are rejected
;; without opening them, then open with `O_NONBLOCK | O_NOCTTY`, stream, and
;; verify that the same regular file kept its snapshot and still holds `name`.
(cfg
  (not windows)
  (define (read-leaf-linux
    [dir : i64]
    [name : (& str)]
    [buffer : (&mut bytes)]
    [hash? : bool]
    [limit : i64]) : Acquired
    (unless
      (linux-component-valid? name)
      (return (AcquireFailed (InvalidPath))))
    (let
      [probe : LinuxStat (linux-probe-leaf dir name)]
      (when
        (< probe.status 0)
        (return (AcquireFailed (linux-errno-reason probe.status))))
      (unless
        (regular-linux-stat? (& probe))
        (return (AcquireFailed (UnexpectedNode))))
      (when (> probe.size limit) (return (AcquiredFile (oversize probe.size))))
      (let
        [fd : i64 (linux-openat dir name linux-file-open-flags)]
        (when (< fd 0) (return (AcquireFailed (linux-errno-reason fd))))
        (let
          [before : LinuxStat (linux-fstat fd)]
          [result : Acquired
            (cond
              [(< before.status 0)
                (AcquireFailed (linux-errno-reason before.status))]
              [(not (regular-linux-stat? (& before)))
                (AcquireFailed (UnexpectedNode))]
              [(not (same-linux-stat? (& probe) (& before)))
                (AcquireFailed (ChangedDuringUse))]
              [(> before.size limit) (AcquiredFile (oversize before.size))]
              [else
                (match (stream-linux! fd buffer hash? limit)
                  [(AcquireFailed why) (AcquireFailed why)]
                  [(AcquiredFile observed)
                    (let
                      [after : LinuxStat (linux-fstat fd)]
                      [named : LinuxStat (linux-probe-leaf dir name)]
                      (cond
                        [(or
                            (not (same-linux-stat? (& before) (& after)))
                            (not (same-linux-stat? (& before) (& named)))
                            (and observed.hashed (!= observed.size before.size)))
                          (AcquireFailed (ChangedDuringUse))]
                        [else
                          (set! observed.size before.size)
                          (AcquiredFile observed)]))])])]
          (linux-close-once fd)
          result)))))

(cfg
  (not windows)
  (define (acquire-beneath
    [root : (& str)]
    [relative : (& str)]
    [buffer : (&mut bytes)]
    [hash? : bool]
    [limit : i64]
    [leaf-directory? : bool]) : Acquired
    (when
      (or
        (= (string.string-length root) 0)
        (>= (string.index-of-byte root 0 (cast 0 : u8)) 0))
      (return (AcquireFailed (RootUnavailable))))
    (let
      [cur : i64 (linux-openat linux-at-fdcwd root linux-dir-open-flags)]
      (when (< cur 0) (return (AcquireFailed (RootUnavailable))))
      (let
        [root-stat : LinuxStat (linux-fstat cur)]
        (when
          (or
            (< root-stat.status 0)
            (!=
              (bit-and root-stat.mode linux-stat-kind-mask)
              linux-stat-directory-mode))
          (linux-close-once cur)
          (return (AcquireFailed (RootUnavailable)))))
      (let
        [total-len : i64 (string.string-length relative)]
        [start : i64 0]
        (when
          (= total-len 0)
          (linux-close-once cur)
          (return (AcquiredFile (empty-observation))))
        (while true
          (let
            [found : i64 (string.index-of-byte relative start (cast '/' : u8))]
            [leaf? : bool (< found 0)]
            [end : i64
              (if leaf?
                total-len
                found)]
            [part : String (string.substring relative start (- end start))]
            (if (and leaf? (not leaf-directory?))
              (let
                [res : Acquired
                  (read-leaf-linux cur (& part) buffer hash? limit)]
                (linux-close-once cur)
                (return res))
              (begin
                (unless
                  (linux-component-valid? (& part))
                  (linux-close-once cur)
                  (return (AcquireFailed (InvalidPath))))
                (let
                  [next : i64 (linux-openat cur (& part) linux-dir-open-flags)]
                  (linux-close-once cur)
                  (when
                    (< next 0)
                    (return (AcquireFailed (linux-errno-reason next))))
                  (when
                    leaf?
                    (linux-close-once next)
                    (return (AcquiredFile (empty-observation))))
                  (set! cur next)
                  (set! start (+ end 1)))))))
        (AcquireFailed (ReadFailed))))))

(cfg
  windows
  (define (windows-reason [result : wx.Outcome]) : RevalidateReason
    (match result
      [(wx.NotFound) (MissingFile)]
      [(or (wx.UnsafeResolution) (wx.CrossVolume)) (EscapesRoot)]
      [(or (wx.WrongKind) (wx.Unsupported) (wx.AttributesUnsupported))
        (UnexpectedNode)]
      [(or (wx.InvalidComponent) (wx.InvalidUtf8 _) (wx.NameTooLong))
        (InvalidPath)]
      [(or (wx.IdentityChanged) (wx.SourceChanged) (wx.LengthMismatch))
        (ChangedDuringUse)]
      [_ (ReadFailed)])))

(cfg
  windows
  (define (stream-windows!
    [reader : (&mut r wx.Reader)]
    [buffer : (&mut bytes)]
    [hash? : bool]
    [limit : i64]) : Acquired
    (let
      [observed : ToolchainFileObservation (empty-observation)]
      [state : sha.Sha256State (sha.new)]
      (set! observed.hashed hash?)
      (while (not (stream-done? (& observed) limit))
        (match (wx.read-into!
          reader
          buffer
          (request (& observed))
          wx.never-cancel)
          [(wx.Progress count)
            (unless
              (absorb! (&mut observed) (&mut state) buffer count)
              (return (AcquireFailed (ReadFailed))))]
          [(wx.EndOfFile) (break)]
          [(wx.ReadError why) (return (AcquireFailed (windows-reason why)))]
          [_ (return (AcquireFailed (ReadFailed)))]))
      (if (finish-hash! (&mut observed) (&mut state))
        (AcquiredFile observed)
        (AcquireFailed (ReadFailed))))))

(cfg
  windows
  (define (read-leaf-windows
    [dir : (& d wx.Directory)]
    [name : (& str)]
    [buffer : (&mut bytes)]
    [hash? : bool]
    [limit : i64]) : Acquired
    (with
      ([reader (wx.open-reader dir name 255 wx.never-cancel) wx.drop-reader])
      (let
        [status : wx.Status (wx.reader-status (& reader))]
        [opened : wx.Outcome status.operation]
        (unless
          (wx.ok-outcome? opened)
          (return (AcquireFailed (windows-reason opened))))
        (let
          [before : wx.SourceSnapshot
            (wx.source-snapshot (& reader) wx.never-cancel)]
          [length : i64 (wx.source-length (& before))]
          (unless
            (wx.ok-outcome? (wx.source-result (& before)))
            (return
              (AcquireFailed (windows-reason (wx.source-result (& before))))))
          (when (> length limit) (return (AcquiredFile (oversize length))))
          (match (stream-windows! (&mut reader) buffer hash? limit)
            [(AcquireFailed why) (AcquireFailed why)]
            [(AcquiredFile observed)
              (let
                [after : wx.SourceSnapshot
                  (wx.source-snapshot (& reader) wx.never-cancel)]
                (cond
                  [(or
                      (not
                        (wx.ok-outcome?
                          (wx.source-compare (& before) (& after))))
                      (and observed.hashed (!= observed.size length)))
                    (AcquireFailed (ChangedDuringUse))]
                  [else
                    (set! observed.size length)
                    (AcquiredFile observed)]))]))))))

(cfg
  windows
  (define (acquire
    [dir : (& d wx.Directory)]
    [relative : (& str)]
    [start : i64]
    [buffer : (&mut bytes)]
    [hash? : bool]
    [limit : i64]
    [leaf-directory? : bool]) : Acquired
    (let
      [found : i64 (string.index-of-byte relative start (cast '/' : u8))]
      [end : i64
        (if (and (< found 0) leaf-directory?)
          (string.string-length relative)
          found)]
      (if (< end 0)
        (read-leaf-windows
          dir
          (&
            (string.substring
              relative
              start
              (- (string.string-length relative) start)))
          buffer
          hash?
          limit)
        (with
          ([child
              (wx.reopen-directory
                dir
                (& (string.substring relative start (- end start)))
                255
                wx.never-cancel)
              wx.drop-directory])
          (let
            [status : wx.Status (wx.directory-status (& child))]
            [opened : wx.Outcome status.operation]
            (cond
              [(not (wx.ok-outcome? opened))
                (AcquireFailed (windows-reason opened))]
              [(< found 0) (AcquiredFile (empty-observation))]
              [else
                (acquire
                  (& child)
                  relative
                  (+ end 1)
                  buffer
                  hash?
                  limit
                  leaf-directory?)])))))))

(cfg
  windows
  (define (acquire-beneath
    [root : (& str)]
    [relative : (& str)]
    [buffer : (&mut bytes)]
    [hash? : bool]
    [limit : i64]
    [leaf-directory? : bool]) : Acquired
    (with
      ([dir (wx.open-root root wx.never-cancel) wx.drop-directory])
      (cond
        [(not
            (let
              [status : wx.Status (wx.directory-status (& dir))]
              (wx.ok-outcome? status.operation)))
          (AcquireFailed (RootUnavailable))]
        [(= (string.string-length relative) 0)
          (AcquiredFile (empty-observation))]
        [else (acquire (& dir) relative 0 buffer hash? limit leaf-directory?)]))))

;; True when the head starts with the first `count` bytes of `magic`.
(define (head-is?
  [observed : (& o ToolchainFileObservation)]
  [magic : (& m (Array u8 8))]
  [count : i64]) : bool
  (and
    (>= observed.head-length count)
    (all? [i (iterator.range 0 count)]
      (= (array-ref observed.head i) (array-ref magic i)))))

;: Whether the file starts with the ELF magic 7f 'E' 'L' 'F'.
(define (elf? [observed : (& o ToolchainFileObservation)]) : bool
  (head-is?
    observed
    (&
      (array
        (cast 127 : u8)
        (cast 69 : u8)
        (cast 76 : u8)
        (cast 70 : u8)
        (cast 0 : u8)
        (cast 0 : u8)
        (cast 0 : u8)
        (cast 0 : u8)))
    4))

;: Archives start with "!<arch>\n". A tool
(define (coff? [observed : (& o ToolchainFileObservation)]) : bool
  (or
    ;; Ordinary AMD64 COFF object (Machine = 0x8664 little-endian).
    (and
      (>= observed.head-length 20)
      (= (array-ref observed.head 0) (cast 0x64 : u8))
      (= (array-ref observed.head 1) (cast 0x86 : u8)))
    ;; Microsoft bigobj AMD64 COFF (Sig1 = 0, Sig2 = 0xFFFF, Version >= 2, Machine = 0x8664).
    (and
      (>= observed.head-length 8)
      (= (array-ref observed.head 0) (cast 0 : u8))
      (= (array-ref observed.head 1) (cast 0 : u8))
      (= (array-ref observed.head 2) (cast 0xff : u8))
      (= (array-ref observed.head 3) (cast 0xff : u8))
      (>=
        (+
          (cast (array-ref observed.head 4) : i64)
          (* 256 (cast (array-ref observed.head 5) : i64)))
        2)
      (= (array-ref observed.head 6) (cast 0x64 : u8))
      (= (array-ref observed.head 7) (cast 0x86 : u8)))))

;: runs on the host, so it is a PE image ("MZ") on Windows and ELF elsewhere,
;: whatever target its profile links for.
(define (shape-ok?
  [shape : (& FileShape)]
  [observed : (& o ToolchainFileObservation)]) : bool
  (match shape
    [(ElfFile) (elf? observed)]
    [(CoffFile) (coff? observed)]
    [(HostExecutable)
      (cfg
        windows
        (head-is?
          observed
          (&
            (array
              (cast 77 : u8)
              (cast 90 : u8)
              (cast 0 : u8)
              (cast 0 : u8)
              (cast 0 : u8)
              (cast 0 : u8)
              (cast 0 : u8)
              (cast 0 : u8)))
          2)
        (elf? observed))]
    [(ArchiveFile)
      (head-is?
        observed
        (&
          (array
            (cast 33 : u8)
            (cast 60 : u8)
            (cast 97 : u8)
            (cast 114 : u8)
            (cast 99 : u8)
            (cast 104 : u8)
            (cast 62 : u8)
            (cast 10 : u8)))
        8)]
    [(or (AnyFile) (DirectoryNode)) true]))

(define (digest-ok?
  [content : (& n.ExpectedContent)]
  [observed : (& o ToolchainFileObservation)]) : bool
  (match content
    [(n.UnspecifiedContent) true]
    [(n.ExactContent identity)
      (and
        observed.hashed
        (= identity.algorithm-version (cast 1 : u32))
        (all? [i (iterator.range 0 32)]
          (= (array-ref identity.sha256 i) (array-ref observed.sha256 i))))]))

(define (judge
  [seal : (& s ToolchainFileSeal)]
  [observed : (& o ToolchainFileObservation)]
  [hash? : bool]) : RevalidateReason
  ;; A row that had to be hashed but outran its read limit is over the limit:
  ;; an unhashed row never passes a hash.
  (cond
    [(and (>= seal.size 0) (!= seal.size observed.size)) (WrongSize)]
    [(or (> observed.size max-file-bytes) (and hash? (not observed.hashed)))
      (LimitExceeded)]
    [(not (shape-ok? (& seal.shape) observed)) (WrongShape)]
    [(not (digest-ok? (& seal.content) observed)) (WrongDigest)]
    [else (ReadFailed)]))

(define (passes?
  [seal : (& s ToolchainFileSeal)]
  [observed : (& o ToolchainFileObservation)]
  [hash? : bool]) : bool
  (and
    (or (< seal.size 0) (= seal.size observed.size))
    (<= observed.size max-file-bytes)
    (or observed.hashed (not hash?))
    (shape-ok? (& seal.shape) observed)
    (digest-ok? (& seal.content) observed)))

;: The seals of every file, tool and default search row a sealed profile
;: names, in profile order: files, tools, then search directories. An object
;: or shared object must be ELF, an archive an archive and a tool a host
;: executable; every row keeps its sealed content, a tool its size; a search
;: row must stay a real directory beneath its root.
(define (profile-seals [profile : (& p n.NativeToolchainProfile)]) : (__tl_dyn-array
    ToolchainFileSeal)
  (let
    [files : i64 (array-length (& profile.files))]
    [out : (__tl_dyn-array ToolchainFileSeal)
      (__tl_make-array
        ToolchainFileSeal
        (+
          files
          (array-length (& profile.tools))
          (array-length (& profile.search-roots))))]
    (for [i (iterator.range 0 files)]
      (let
        [path : (& p n.NativePathRef) (& (array-ref profile.files i).path)]
        (set!
          (array-ref out i)
          (ToolchainFileSeal
            (string.copy (& path.root-id))
            (string.copy (& path.relative))
            (match profile.target
              [(n.WindowsX86_64)
                (match path.kind
                  [(n.ObjectFile) (CoffFile)]
                  [(or (n.StaticArchiveFile) (n.ImportLibraryFile))
                    (ArchiveFile)]
                  [_ (AnyFile)])]
              [(n.LinuxX86_64)
                (match path.kind
                  [(or (n.ObjectFile) (n.SharedObjectFile)) (ElfFile)]
                  [(n.StaticArchiveFile) (ArchiveFile)]
                  [_ (AnyFile)])])
            -1
            (clone.deep path.content)))))
    (for [i (iterator.range 0 (array-length (& profile.tools)))]
      (let
        [tool : (& p n.ProfileTool) (& (array-ref profile.tools i))]
        (set!
          (array-ref out (+ files i))
          (ToolchainFileSeal
            (string.copy (& tool.root-id))
            (string.copy (& tool.relative))
            (HostExecutable)
            (cast tool.size : i64)
            (n.ExactContent (clone.deep tool.content))))))
    (let
      [base : i64 (+ files (array-length (& profile.tools)))]
      (for [i (iterator.range 0 (array-length (& profile.search-roots)))]
        (set!
          (array-ref out (+ base i))
          (directory-seal (& (array-ref profile.search-roots i))))))
    out))

;: The seal of one default search directory.
(define (directory-seal [row : (& p n.ProfileSearchRoot)]) : ToolchainFileSeal
  (ToolchainFileSeal
    (string.copy (& row.root-id))
    (string.copy (& row.relative))
    (DirectoryNode)
    -1
    (n.UnspecifiedContent)))

;: Acquire, read and check every row beneath its bound root. A row is hashed
;: in full when it declares a digest or `hash-all?` asks; otherwise only its
;: head is read and its size comes from the acquired file's snapshot. The
;: hashed rows together read at most `budget` bytes (`max-total-bytes` in
;: use), and a row that must be hashed past it fails as over the limit. Any
;: failure returns the first failing row and no partial inventory.
(define (revalidate
  [bindings : (& b ToolchainRootBindings)]
  [seals : (& s (__tl_dyn-array ToolchainFileSeal))]
  [hash-all? : bool]
  [budget : i64]) : ToolchainInventory
  (match (validate bindings seals)
    [(InventoryRejected why) (return (InventoryRejected why))]
    [_ unit])
  (let
    [out : (__tl_dyn-array ToolchainFileObservation)
      (__tl_make-array ToolchainFileObservation (array-length seals))]
    [buffer : byte_buf.ByteBuf
      (byte_buf.from-array (__tl_make-array u8 buffer-bytes))]
    [view : (&mut buffer bytes) (byte_buf.as-mut-bytes (&mut buffer))]
    [total : i64 0]
    (for [i (iterator.range 0 (array-length seals))]
      (let
        [seal : (& s ToolchainFileSeal) (& (array-ref (deref seals) i))]
        [root : (& b n.NativeRootBinding)
          (& (array-ref bindings.roots (bound-root bindings (& seal.root-id))))]
        [hash? : bool
          (and
            (not (directory? (& seal.shape)))
            (or
              hash-all?
              (match (& seal.content)
                [(n.ExactContent _) true]
                [_ false])))]
        [limit : i64
          (if (>= seal.size 0)
            seal.size
            (if (< (- budget total) max-file-bytes)
              (- budget total)
              max-file-bytes))]
        (match (acquire-beneath
          (& root.host-path)
          (& seal.relative)
          view
          hash?
          limit
          (directory? (& seal.shape)))
          [(AcquireFailed why)
            (return (reject i (& seal.root-id) (& seal.relative) why))]
          [(AcquiredFile observed)
            (unless
              (passes? seal (& observed) hash?)
              (return
                (reject
                  i
                  (& seal.root-id)
                  (& seal.relative)
                  (judge seal (& observed) hash?))))
            (when observed.hashed (+= total observed.size))
            (when
              (> total budget)
              (return
                (reject i (& seal.root-id) (& seal.relative) (LimitExceeded))))
            (set! (array-ref out i) observed)])))
    (InventoryAdmitted out)))