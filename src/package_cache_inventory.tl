;; Offline verification for host-Git package checkouts. The raw commit binds
;; the inventory root to the lock, reconstructed Git trees bind the record IDs
;; to that root, and file contents are checked against their Git blob IDs.
(import git_checkout_inventory_core as inv)
(import git_object_core as git)
(import stdlib.byte_buf as bytes)
(import stdlib.byte_buf_core as buffer)
(import stdlib.crypto_sha1_git as sha1)
(import stdlib.crypto_sha256 as sha256)
(cfg windows (import stdlib.env))
(import stdlib.fs)
(import stdlib.fs_rooted as rooted)
(import stdlib.clone as clone_gen)
(import stdlib.hashmap)
(import stdlib.io)
(import stdlib.iterator)
(import stdlib.str_cat_runtime as str_cat)
(import stdlib.string)
(import (hashmap.hashmap String i64) as name_map)

(define package-cache-inventory-name : String
  ".typelisp-cache-inventory")
(define package-cache-commit-proof-name : String
  ".typelisp-cache-commit")
(define package-cache-metadata-name : String
  "typelisp-cache-entry.txt")
(define package-cache-complete-marker-name : String
  ".typelisp-cache-complete")

(define (package-cache-inventory-bookkeeping? [name : (& str)])
  (:cold) : bool
  (or
    (string.eq name ".git")
    (string.eq name (& package-cache-inventory-name))
    (string.eq name (& package-cache-commit-proof-name))
    (string.eq name (& package-cache-metadata-name))
    (string.eq name (& package-cache-complete-marker-name))))

;; Only an already published checkout can contain generated build outputs.
(defenum CheckoutPolicy
  (Initial)
  (Cached))

;; Acquisition and close belong to the transaction (or a standalone cache
;; query). A walk borrows that root, owning only its descendant handles.
(defstruct Checkout
  (:lifetimes dir)
  (directory (& dir rooted.Directory))
  (policy CheckoutPolicy)
  (cancel (-> bool)))

(define (package-inventory-build-output? [normalized : (& str)])
  (:cold) : bool
  (let
    [size : i64 (string.string-length normalized)]
    (unless
      (or (= size 6) (and (> size 6) (= (git.git-object-byte normalized 6) 47)))
      (return false))
    (for [i (iterator.range 0 6)]
      (let
        [byte : i64 (git.git-object-byte normalized i)]
        (unless
          (=
            (cfg windows (cast (env.ascii-fold (cast byte : u8)) : i64) byte)
            (git.git-object-byte "target" i))
          (return false))))
    true))

(define (package-inventory-native-search-path? [normalized : (& str)])
  (:cold) : bool
  (let
    [separator : i64 (string.index-of-byte normalized 0 (cast 47 : u8))]
    [first : String
      (if (< separator 0)
        (string.copy normalized)
        (string.substring normalized 0 separator))]
    (and
      (not (package-inventory-build-output? normalized))
      (not (package-cache-inventory-bookkeeping? (& first))))))

(define (package-inventory-commit-format [commit : (& str)])
  (:cold) : git.GitObjectFormat
  (if (= (string.string-length commit) 40)
    (Sha1)
    (Sha256)))

(define (package-inventory-sha1 [preimage : String])
  (:cold) : String
  (match (sha1.git-digest (bytes.str-as-bytes (& preimage)))
    [(GitSha1FinalizeErr _) ""]
    [(GitSha1FinalizeOk digest)
      (let
        [out : buffer.ByteBufBuilder (buffer.byte-buf-builder-with-capacity 20)]
        (for [i (iterator.range 0 20)]
          (buffer.byte-buf-builder-push
            (&mut out)
            (sha1.digest-byte (& digest) i)))
        (buffer.byte-buf-builder-finish-string (& out)))]))

(define (package-inventory-sha256 [preimage : String])
  (:cold) : String
  (match (sha256.digest (bytes.str-as-bytes (& preimage)))
    [(Sha256FinalizeErr _) ""]
    [(Sha256FinalizeOk digest)
      (let
        [out : buffer.ByteBufBuilder (buffer.byte-buf-builder-with-capacity 32)]
        (for [i (iterator.range 0 32)]
          (buffer.byte-buf-builder-push
            (&mut out)
            (sha256.digest-byte (& digest) i)))
        (buffer.byte-buf-builder-finish-string (& out)))]))

(define (package-inventory-digest [preimage : (& str)])
  (:cold) : String
  (match (sha256.digest (bytes.str-as-bytes preimage))
    [(Sha256FinalizeOk digest) (sha256.to-hex (& digest))]
    [_ ""]))

(define (package-inventory-object-id
  [format : (& git.GitObjectFormat)]
  [kind : git.GitObjectKind]
  [content : (& str)])
  (:cold) : git.ResultGitObjectId
  (match format
    [(Sha1)
      (git.git-object-identity (Sha1) kind content package-inventory-sha1)]
    [(Sha256)
      (git.git-object-identity (Sha256) kind content package-inventory-sha256)]))

(define (package-inventory-verified-commit [commit : (& str)] [raw : (& str)])
  (:cold) : git.ResultGitCommit
  (let
    [format : git.GitObjectFormat (package-inventory-commit-format commit)]
    [observed (try (package-inventory-object-id (& format) (Commit) raw))]
    (unless
      (string.eq (& observed.hex) commit)
      (return (Err "checkout inventory commit proof does not match the lock")))
    (git.git-object-decode-commit
      format
      raw
      (& (git.GitObjectLimits 16777216 1024 0 0 0 0 0)))))

(define (package-inventory-mode [kind : (& inv.GitInventoryKind)])
  (:cold) : String
  (match kind
    [(Directory) "40000 "]
    [(Regular) "100644 "]
    [(Executable) "100755 "]))

(defstruct PackageBlobHash
  (sha1 sha1.GitSha1State)
  (sha256 sha256.Sha256State)
  (use-sha1 bool))

(define (package-blob-update!
  [state : (&mut PackageBlobHash)]
  [data : (& bytes)])
  (:cold) : bool
  (if state.use-sha1
    (match (sha1.update! (&mut state.sha1) data)
      [(GitSha1UpdateOk) true]
      [_ false])
    (match (sha256.update! (&mut state.sha256) data)
      [(Sha256UpdateOk) true]
      [_ false])))

(define (package-blob-finished?
  [state : (&mut PackageBlobHash)]
  [expected : (& str)])
  (:cold) : bool
  (if state.use-sha1
    (match (sha1.finalize! (&mut state.sha1))
      [(GitSha1FinalizeErr _) false]
      [(GitSha1FinalizeOk digest)
        (for [i (iterator.range 0 20)]
          (when
            (!=
              (cast (sha1.digest-byte (& digest) i) : i64)
              (git.git-object-byte expected i))
            (return false)))
        true])
    (match (sha256.finalize! (&mut state.sha256))
      [(Sha256FinalizeErr _) false]
      [(Sha256FinalizeOk digest)
        (for [i (iterator.range 0 32)]
          (when
            (!=
              (cast (sha256.digest-byte (& digest) i) : i64)
              (git.git-object-byte expected i))
            (return false)))
        true])))

(defenum BlobVerification
  (:must-use)
  (BlobMatches)
  (BlobMismatch)
  (BlobUnavailable)
  (BlobCancelled))

(define (physical-mismatch? [operation : rooted.Outcome]) : bool
  (match operation
    [(or (NotFound) (WrongKind) (UnsafeResolution) (InvalidComponent)
         (InvalidUtf8 _) (NameTooLong) (ModeFailure) (LengthMismatch))
      true]
    [_ false]))

(define (blob-failure [operation : rooted.Outcome]) : BlobVerification
  (match operation
    [(Cancelled) BlobCancelled]
    [_
      (if (physical-mismatch? operation)
        BlobMismatch
        BlobUnavailable)]))

(define (package-blob-hash-matches?
  [file : (&mut rooted.Reader)]
  [use-sha1 : bool]
  [entry : (& inv.GitInventoryEntry)]
  [chunk : (&mut bytes.ByteBuf)]
  [cancel : (-> bool)])
  (:cold) : BlobVerification
  (let
    [executable : bool (= (inv.git-inventory-kind-tag (& entry.kind)) 3)]
    [metadata (rooted.check-reader file entry.blob-length executable cancel)]
    (unless (rooted.ok? metadata) (return (blob-failure metadata))))
  (let
    [state : PackageBlobHash (PackageBlobHash (sha1.new) (sha256.new) use-sha1)]
    [size : String (string.int->string entry.blob-length)]
    [prefix : String (str_cat.str-cat-scoped "blob " size)]
    [end : bytes.ByteBuf (bytes.push (bytes.with-capacity 1) (cast 0 : u8))]
    [remaining : i64 entry.blob-length]
    [capacity : i64 (bytes.len chunk)]
    (unless
      (and
        (package-blob-update! (&mut state) (bytes.str-as-bytes (& prefix)))
        (package-blob-update! (&mut state) (bytes.as-bytes (& end))))
      (return BlobUnavailable))
    ;; A short read is progress. Require EOF even after exactly the promised
    ;; length so a growing file cannot be admitted by its matching prefix.
    (while true
      (match (rooted.read-into!
        file
        (bytes.as-mut-bytes chunk)
        (if (>= remaining capacity)
          capacity
          (+ remaining 1))
        cancel)
        [(Err reason)
          (return
            (match reason
              [(Cancelled) BlobCancelled]
              [_ BlobUnavailable]))]
        [(Ok count)
          (when
            (= count 0)
            (return
              (if (and
                (= remaining 0)
                (package-blob-finished? (&mut state) (& entry.object-id)))
                BlobMatches
                BlobMismatch)))
          (when (> count remaining) (return BlobMismatch))
          (unless
            (package-blob-update!
              (&mut state)
              (bytes.bytes-slice-view (bytes.as-bytes chunk) 0 count))
            (return BlobUnavailable))
          (-= remaining count)]))
    BlobUnavailable))

(define (package-inventory-check-blob
  [format : (& git.GitObjectFormat)]
  [parent : (& rooted.Directory)]
  [name : (& str)]
  [entry : (& inv.GitInventoryEntry)]
  [chunk : (&mut bytes.ByteBuf)]
  [cancel : (-> bool)])
  (:cold) : (Tuple BlobVerification rooted.Outcome)
  (with
    ([file (rooted.open-reader parent name cancel) rooted.drop-reader])
    (let
      [opened (rooted.reader-status (& file))]
      (unless
        (rooted.ok? opened.operation)
        (return (tuple (blob-failure opened.operation) opened.close)))
      (let
        [result
          (package-blob-hash-matches?
            (&mut file)
            (= (inv.git-inventory-format-tag format) 1)
            entry
            chunk
            cancel)]
        (tuple result (rooted.close-reader! (&mut file)))))))

(defstruct VerificationError
  (reason String)
  (path String)
  (unavailable bool))

(defenum ResultPackageInventoryWalk
  (:must-use)
  (Ok i64)
  (Err VerificationError))

(clone_gen.gen-clone VerificationError)

(defenum ResultPackageListing
  (:must-use)
  (Ok (Tuple String i64))
  (Err VerificationError))

(clone_gen.gen-clone ResultPackageListing)

(define (invalid [reason : String]) : VerificationError
  (VerificationError reason "" false))

(define (unavailable [reason : String]) : VerificationError
  (VerificationError reason "" true))

;; An independent close failure is operational. Keep the primary diagnostic,
;; including its separate path for the cache command's redaction policy.
(define (close-failed? [outcome : rooted.Outcome]) : bool
  (match outcome
    [(or (Ok) (Closed)) false]
    [_ true]))

(define (with-close-error [failure : VerificationError]) : VerificationError
  (VerificationError
    (str_cat.str-cat-scoped failure.reason "; checkout inventory: close failed")
    failure.path
    true))

(define (closed-walk
  [result : ResultPackageInventoryWalk]
  [closed : rooted.Outcome]
  [path : (& str)]) : ResultPackageInventoryWalk
  (unless (close-failed? closed) (return result))
  (match result
    [(Ok _) (Err (package-inventory-mismatch "close failed" path true))]
    [(Err failure) (Err (with-close-error failure))]))

(define (directory-failure [operation : rooted.Outcome] [display : (& str)]) : ResultPackageInventoryWalk
  (let
    [invalid? (physical-mismatch? operation)]
    (Err
      (package-inventory-mismatch
        (match operation
          [(Cancelled) "cancelled"]
          [_
            (if invalid?
              "invalid checkout directory"
              "cannot inspect checkout directory")])
        display
        (not invalid?)))))

(define (package-inventory-directory-kind [path : (& str)] [root : bool])
  (:cold) : String
  (if root
    "."
    (string.copy path)))

(define (package-inventory-mismatch
  [action : String]
  [path : (& str)]
  [unavailable? : bool])
  (:cold) : VerificationError
  (VerificationError
    (str_cat.str-cat-scoped "checkout inventory: " action)
    (string.copy path)
    unavailable?))

(define (verification-message
  [failure : (& VerificationError)]
  [path : (& str)]) : String
  (if (string.eq path "")
    (string.copy (& failure.reason))
    (string.concat4-borrowed (& failure.reason) " at `" path "`")))

;; The walk reads one file at a time. Reuse its buffer across all subtrees
;; so reader and cancellation callbacks run in the caller's arena.
(defstruct InventoryWalk
  (remaining i64)
  (chunk bytes.ByteBuf))

;; Close each child before propagating a failed subtree.
(define (package-inventory-child
  [inventory : (& owner inv.GitCheckoutInventory)]
  [parent : (& rooted.Directory)]
  [name : (& str)]
  [entry : (& owner inv.GitInventoryEntry)]
  [index : i64]
  [depth : i64]
  [checkout : (& (Checkout root))]
  [derived : bool]
  [walk : (&mut InventoryWalk)]) : ResultPackageInventoryWalk
  (when
    (> depth fs.owned-tree-max-depth)
    (return
      (Err
        (package-inventory-mismatch
          "invalid checkout directory"
          (& entry.path)
          false))))
  (with
    ([child (rooted.reopen-directory parent name) rooted.drop-directory])
    (let
      [opened (rooted.directory-status (& child))]
      (unless
        (rooted.ok? opened.operation)
        (return
          (closed-walk
            (directory-failure opened.operation (& entry.path))
            opened.close
            (& entry.path))))
      (let
        [result
          (package-inventory-verify-tree
            inventory
            (& child)
            (& entry.path)
            (& entry.object-id)
            index
            depth
            checkout
            derived
            walk)]
        (closed-walk
          result
          (rooted.close-directory! (&mut child))
          (& entry.path))))))

;; Only a physical untracked output directory gets the cached exclusion.
(define (package-inventory-output [parent : (& rooted.Directory)]) : ResultPackageInventoryWalk
  (with
    ([target (rooted.reopen-directory parent "target") rooted.drop-directory])
    (let
      [opened (rooted.directory-status (& target))]
      (match opened.operation
        [(Ok)
          (closed-walk (Ok 1) (rooted.close-directory! (&mut target)) "target")]
        [(or (WrongKind) (UnsafeResolution))
          (closed-walk (Ok 0) opened.close "target")]
        [_
          (closed-walk
            (Err
              (package-inventory-mismatch
                "cannot inspect checkout directory"
                "target"
                true))
            opened.close
            "target")]))))

;; Only the bounded payload escapes the scan. Drop the native query page,
;; conversion buffers and listing cursor before descending into any child.
(define (package-inventory-list
  [dir : (& rooted.Directory)]
  [display : (& str)]
  [remaining : i64]
  [cancel : (-> bool)]) : ResultPackageListing
  (let
    [listing (rooted.list-directory dir 4194304 remaining cancel)]
    (unless
      (rooted.ok? listing.status.operation)
      (let
        [failure
          (package-inventory-mismatch
            (match listing.status.operation
              [(Cancelled) "cancelled"]
              [_ "cannot list"])
            display
            true)]
        (return
          (Err
            (if (close-failed? listing.status.close)
              (with-close-error failure)
              failure)))))
    (when
      (close-failed? listing.status.close)
      (return (Err (package-inventory-mismatch "close failed" display true))))
    (Ok (tuple listing.names listing.count))))

;; The decoder has already checked parent relationships and canonical order.
;; Each frame enumerates actual names byte-for-byte, then consumes exactly its
;; immediate children plus their subtrees. Only verified direct children enter
;; the reconstructed Git tree preimage.
(define (package-inventory-verify-tree
  [inventory : (& owner inv.GitCheckoutInventory)]
  [dir : (& rooted.Directory)]
  [relative : (& str)]
  [tree : (& str)]
  [index : i64]
  [depth : i64]
  [checkout : (& (Checkout root))]
  [derived : bool]
  [walk : (&mut InventoryWalk)])
  (:cold) : ResultPackageInventoryWalk
  (let
    [cancel checkout.cancel]
    [outputs
      (match checkout.policy
        [(Initial) false]
        [(Cached) true])]
    [root : bool (= depth 0)]
    [display : String (package-inventory-directory-kind relative root)]
    [listing
      (try
        (with-scratch
          ;; Check the callback under scratch rules. The arena checker
          ;; attributes growth of the private name buffer to this callback,
          ;; but the scan only polls it and closes its cursor locally.
          (if (cancel)
            (ResultPackageListing.Err
              (package-inventory-mismatch "cancelled" (& display) true))
            (unsafe
              (package-inventory-list dir (& display) walk.remaining cancel)))))]
    [names (tuple-ref listing 0)]
    [count (tuple-ref listing 1)]
    (-= walk.remaining count)
    (let
      [actual : name_map.Map (name_map.with-capacity count)]
      [start : i64 0]
      [actual-count : i64 0]
      [expected-count : i64 0]
      [tracked-target : bool false]
      [cursor : i64 index]
      [parent-length : i64
        (if root
          -1
          (string.string-length relative))]
      [raw : buffer.ByteBufBuilder (buffer.byte-buf-builder-new)]
      (for [_i (iterator.range 0 count)]
        (when
          (cancel)
          (return
            (Err (package-inventory-mismatch "cancelled" (& display) true))))
        (let
          [end (string.index-of-byte (& names) start (cast 0 : u8))]
          [name (string.substring (& names) start (- end start))]
          (set! start (+ end 1))
          (unless
            (and root (package-cache-inventory-bookkeeping? (& name)))
            (name_map.insert-ref! (&mut actual) name 1)
            (+= actual-count 1))))
      (while (< cursor (array-length inventory.entries))
        (let
          [entry : (& owner inv.GitInventoryEntry)
            (& (array-ref inventory.entries cursor))]
          (when
            (or
              (!=
                (inv.git-inventory-path-parent-length (& entry.path))
                parent-length)
              (and
                (not root)
                (not (string.is-string-prefix-at (& entry.path) relative 0))))
            (break))
          (let
            [name : (& owner str)
              (string.substring-view
                (& entry.path)
                (+ parent-length 1)
                (- (string.string-length (& entry.path)) (+ parent-length 1)))]
            [directory : bool (= (inv.git-inventory-kind-tag (& entry.kind)) 1)]
            [target : bool
              (and outputs root (package-inventory-build-output? name))]
            (unless
              (and
                (name_map.contains-borrowed? (& actual) name)
                (< (string.index-of-byte name 0 (cast 92 : u8)) 0)
                (< (string.index-of-byte name 0 (cast 58 : u8)) 0))
              (return
                (Err
                  (package-inventory-mismatch
                    "missing or unsupported path"
                    (& entry.path)
                    false))))
            (when target (set! tracked-target true))
            (+= cursor 1)
            (+= expected-count 1)
            (when
              (cancel)
              (return
                (Err
                  (package-inventory-mismatch "cancelled" (& entry.path) true))))
            (if directory
              (let
                [next
                  (try
                    (package-inventory-child
                      inventory
                      dir
                      name
                      entry
                      cursor
                      (+ depth 1)
                      checkout
                      (or derived target)
                      walk))]
                (set! cursor next))
              (let
                [checked
                  (package-inventory-check-blob
                    (& inventory.format)
                    dir
                    name
                    entry
                    (&mut walk.chunk)
                    cancel)]
                [result : ResultPackageInventoryWalk
                  (match (tuple-ref checked 0)
                    [(BlobMatches) (Ok cursor)]
                    [(BlobMismatch)
                      (Err
                        (package-inventory-mismatch
                          "changed file"
                          (& entry.path)
                          false))]
                    [(BlobUnavailable)
                      (Err
                        (package-inventory-mismatch
                          "cannot read file"
                          (& entry.path)
                          true))]
                    [(BlobCancelled)
                      (Err
                        (package-inventory-mismatch
                          "cancelled"
                          (& entry.path)
                          true))])]
                (try (closed-walk result (tuple-ref checked 1) (& entry.path)))
                unit))
            (buffer.byte-buf-builder-append-string
              (&mut raw)
              (package-inventory-mode (& entry.kind)))
            (buffer.byte-buf-builder-append-string
              (&mut raw)
              (string.copy name))
            (buffer.byte-buf-builder-push (&mut raw) (cast 0 : u8))
            (buffer.byte-buf-builder-append-string
              (&mut raw)
              (string.copy (& entry.object-id))))))
      (when
        (and
          outputs
          root
          (not tracked-target)
          (name_map.contains-borrowed? (& actual) "target"))
        (-= actual-count (try (package-inventory-output dir))))
      (unless
        (or derived (= actual-count expected-count))
        (return
          (Err
            (package-inventory-mismatch
              "unexpected checkout entries"
              (& display)
              false))))
      (let
        [body : String (buffer.byte-buf-builder-finish-string (& raw))]
        (match (package-inventory-object-id
          (& inventory.format)
          (Tree)
          (& body))
          [(Ok id)
            (if (string.eq (& id.binary) tree)
              (Ok cursor)
              (Err
                (package-inventory-mismatch
                  "Git tree ID mismatch"
                  (& display)
                  false)))]
          [(Err message) (Err (invalid message))])))))

(define (package-inventory-verify
  [checkout : (& (Checkout dir))]
  [commit : (& str)]
  [raw : (& str)]
  [inventory : (& inv.GitCheckoutInventory)])
  (:cold) : ResultPackageInventoryWalk
  (let
    [decoded
      (match (package-inventory-verified-commit commit raw)
        [(Ok value) value]
        [(Err message) (return (Err (invalid message)))])]
    [id
      (match (git.git-object-id-from-hex
        (package-inventory-commit-format commit)
        commit)
        [(Ok value) value]
        [(Err message) (return (Err (invalid message)))])]
    (unless
      (and
        (=
          (inv.git-inventory-format-tag (& inventory.format))
          (inv.git-inventory-format-tag (& id.format)))
        (string.eq (& inventory.commit) (& id.binary))
        (string.eq (& inventory.tree) (& decoded.tree.binary)))
      (return
        (Err
          (invalid
            "checkout inventory does not match the locked commit and tree"))))
    (let
      ;; Share the owned-tree cleanup work limit across every directory,
      ;; including excluded names and additional cached output.
      [walk
        (InventoryWalk 262144 (bytes.from-array (__tl_make-array u8 65536)))]
      [count
        (try
          (package-inventory-verify-tree
            inventory
            checkout.directory
            ""
            (& inventory.tree)
            0
            0
            checkout
            false
            (&mut walk)))]
      (if (= count (array-length inventory.entries))
        (Ok count)
        (Err (invalid "checkout inventory: unconsumed records"))))))

(define (package-inventory-size-from-listing [text : (& text str)])
  (:cold) : i64
  (let
    [digits : (& text str) (string.trim-left-view text)]
    [size : i64 (string.string-length digits)]
    [value : i64 0]
    (when (= size 0) (return -1))
    (for [i (iterator.range 0 size)]
      (let
        [digit : i64 (- (git.git-object-byte digits i) 48)]
        (when
          (or
            (< digit 0)
            (> digit 9)
            (> value (/ (- inv.git-inventory-max-i64 digit) 10)))
          (return -1))
        (set! value (+ (* 10 value) digit))))
    value))

(defenum ResultPackageInventoryEntry
  (:must-use)
  (Ok inv.GitInventoryEntry)
  (Err String))

;; git ls-tree -r -t -l -z --full-tree: MODE TYPE OID SIZE<TAB>PATH<NUL>.
(define (package-inventory-listing-entry
  [format : (& git.GitObjectFormat)]
  [row : (& row str)])
  (:cold) : ResultPackageInventoryEntry
  (let
    [tab : i64 (string.index-of-byte row 0 (cast 9 : u8))]
    [width : i64
      (if (= (inv.git-inventory-format-tag format) 1)
        40
        64)]
    [id-end : i64 (+ 12 width)]
    (when
      (or (<= tab id-end) (!= (git.git-object-byte row id-end) 32))
      (return (Err "checkout inventory: invalid Git tree listing")))
    (let
      [prefix : (& row str) (string.substring-view row 0 12)]
      [directory : bool (string.eq prefix "040000 tree ")]
      [kind : inv.GitInventoryKind
        (cond
          [directory (Directory)]
          [(string.eq prefix "100644 blob ") (Regular)]
          [(string.eq prefix "100755 blob ") (Executable)]
          [else
            (return (Err "checkout inventory: unsupported Git tree entry mode"))])]
      [size : i64
        (if directory
          0
          (package-inventory-size-from-listing
            (string.substring-view row (+ id-end 1) (- tab (+ id-end 1)))))]
      [oid : (& row str) (string.substring-view row 12 width)]
      [id
        (match (git.git-object-id-from-hex
          (if (= width 40)
            (Sha1)
            (Sha256))
          oid)
          [(Ok value) value]
          [(Err message) (return (Err message))])]
      (when
        (< size 0)
        (return (Err "checkout inventory: invalid Git blob size")))
      (Ok
        (inv.GitInventoryEntry
          kind
          (string.substring
            row
            (+ tab 1)
            (- (string.string-length row) (+ tab 1)))
          id.binary
          size)))))

(define (package-inventory-from-git
  [commit : (& str)]
  [raw : (& str)]
  [listing : (& listing str)])
  (:cold) : inv.ResultGitCheckoutInventory
  (let
    [format : git.GitObjectFormat (package-inventory-commit-format commit)]
    [id
      (match (git.git-object-id-from-hex
        (package-inventory-commit-format commit)
        commit)
        [(Ok value) value]
        [(Err message) (return (Err message))])]
    [decoded
      (match (package-inventory-verified-commit commit raw)
        [(Ok value) value]
        [(Err message) (return (Err message))])]
    [length : i64 (string.string-length listing)]
    [count : i64 0]
    [cursor : i64 0]
    (for [i (iterator.range 0 length)]
      (when (= (git.git-object-byte listing i) 0) (+= count 1)))
    (let
      [entries : (__tl_dyn-array inv.GitInventoryEntry)
        (__tl_make-array inv.GitInventoryEntry count)]
      (for [i (iterator.range 0 count)]
        (let
          [end : i64 (string.index-of-byte listing cursor (cast 0 : u8))]
          [row : (& listing str)
            (string.substring-view listing cursor (- end cursor))]
          [entry
            (match (package-inventory-listing-entry (& format) row)
              [(Ok value) value]
              [(Err message) (return (Err message))])]
          (set! (array-ref entries i) entry)
          (set! cursor (+ end 1))))
      (if (= cursor length)
        (Ok
          (inv.GitCheckoutInventory
            format
            id.binary
            decoded.tree.binary
            entries))
        (Err "checkout inventory: unterminated Git tree listing")))))

(test
  package-inventory-native-search-root-policy
  (unless
    (and
      (package-inventory-native-search-path? "vendor/lib")
      (package-inventory-native-search-path? "vendor/target")
      (not (package-inventory-native-search-path? "target"))
      (not (package-inventory-native-search-path? "target/dev"))
      (not (package-inventory-native-search-path? ".git/objects")))
    (io.panic
      "native search roots must be outside checkout inventory exclusions")))