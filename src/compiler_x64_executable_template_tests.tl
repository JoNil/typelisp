;; compiler_x64_executable_template_tests.tl - Registry, identity, and drift tests.
(import stdlib.iterator)
(import compiler_x64_executable_template as x64)
(import compiler_x64_executable_template_events as x64_events)
(import compiler_x64_executable_template_evidence as x64_evidence)
(import compiler_x64_executable_template_catalog as catalog)
(import compiler_backend_program_data as program_data)
(import compiler_backend_runtime_common as runtime_common)
(import compiler_backend_runtime_linux as runtime_linux)
(import compiler_backend_runtime_windows as runtime_windows)
(import stdlib.string)
(import stdlib.test)

(test
  compiler-x64-template-compact-alloc
  (let
    [speed (catalog.compiler-x64-template-registry-gate (LinuxRuntimeAlloc))]
    (test.assert-i64-eq
      speed.expected-rendered-size
      11670
      "full allocator size")
    (test.assert-i64-eq
      speed.expected-rendered-hash
      404513486
      "full allocator hash")
    ;; Each render checks its complete payload against the selected identity.
    ;; Mode 1 is an open image, mode 8 the runtime of the -Os stdlib archive.
    (for [mode (iterator.range 0 9)]
      (let
        [features
          (runtime_common.CompilerBackendRuntimeFeatures
            true
            true
            true
            (= mode 3)
            (= mode 4)
            false
            (= mode 5)
            (= mode 6)
            (if (= mode 7)
              95
              31))]
        [body
          (program_data.compiler-backend-runtime-functions-for-target
            (Linux)
            features
            (and (!= mode 1) (!= mode 8))
            (!= mode 2)
            (= mode 8)
            true)]
        (test.assert-true
          (and
            (=
              (string.contains
                (& body)
                "tl_alloc_zeroed:\n    pushq %rdi\n    call tl_alloc\n")
              (or (= mode 0) (= mode 8)))
            (=
              (string.contains (& body) ".L_tl_alloc_zeroed_bulk:")
              (and (!= mode 0) (!= mode 8))))
          "only ordinary closed size builds and the archive share the allocator")))))

(test
  compiler-x64-template-arena-sanitizer-variants
  (let
    [mode : i64 0]
    (while (< mode 4)
      (let
        [features : runtime_common.CompilerBackendRuntimeFeatures
          (runtime_common.CompilerBackendRuntimeFeatures
            true
            true
            true
            (!= (bit-and mode 1) 0)
            (!= (bit-and mode 2) 0)
            false
            false
            false
            ;; Every runtime leaf except the global allocator (32); 64 is the
            ;; arena sanitizer entry.
            95)]
        [linux : String
          (runtime_linux.compiler-backend-runtime-functions-for-executable
            (& features)
            false
            false)]
        [windows : String
          (runtime_windows.compiler-backend-runtime-functions-for-executable
            (& features)
            false
            true)]
        ;; Each call above passes the exact registered payload identity for
        ;; its target/profile/debug combination before reaching these checks.
        (test.assert-true
          (string.contains (& linux) "tl_arena_sanitize_enable:")
          "Linux selects the sanitizer entry")
        (test.assert-true
          (string.contains (& linux) "movq $28, %rax")
          "Linux quarantine discards resident pages")
        (test.assert-true
          (string.contains (& linux) "movq $10, %rax")
          "Linux quarantine makes retired mappings inaccessible")
        (test.assert-false
          (string.contains (& linux) "movq $11, %rax")
          "Linux retirement never releases quarantined address ranges")
        (test.assert-true
          (string.contains (& windows) "tl_arena_sanitize_enable:")
          "Windows selects the sanitizer entry")
        (test.assert-true
          (string.contains (& windows) "movq $0x4000, %r8")
          "Windows quarantine decommits without releasing the reservation")
        (test.assert-true
          (string.contains (& windows) "rep stosb")
          "Windows poisons in-segment rewind ranges")
        (test.assert-true
          (and
            (string.contains (& windows) "jz .L_tl_arena_destroy_win_oom\n")
            (string.contains (& windows) "jz .L_tl_region_reset_win_oom\n"))
          "VirtualFree failures share an abort call within each function")
        (set! mode (+ mode 1))))))

(define (compiler-x64-template-test-kind-eq?
  [left : x64_events.CompilerX64TemplateEventKind]
  [right : x64_events.CompilerX64TemplateEventKind]) : bool
  (=
    (x64.compiler-x64-template-enum-tag left)
    (x64.compiler-x64-template-enum-tag right)))

(define (compiler-x64-template-test-event-count-kind
  [transcript : (& transcript str)]
  [expected : x64_events.CompilerX64TemplateEventKind]) : i64
  (let
    [events : x64_events.CompilerX64TemplateEventSeq
      (x64_events.compiler-x64-template-events transcript)]
    [count : i64 0]
    (for [at (iterator.range 0 events.count)]
      (match (x64_events.compiler-x64-template-event-ref events at)
        [(Ok event)
          (when
            (compiler-x64-template-test-kind-eq? event.kind expected)
            (+= count 1))]
        [(Err _) unit]))
    count))

(define (compiler-x64-template-test-runtime-variants
  [profile : bool]
  [arena-debug : bool]
  [startup-profile : bool]
  [extra-features : bool]) : unit
  (let
    [features : runtime_common.CompilerBackendRuntimeFeatures
      (runtime_common.CompilerBackendRuntimeFeatures
        true
        extra-features
        true
        arena-debug
        profile
        extra-features
        startup-profile
        extra-features
        63)]
    [linux : String
      (runtime_linux.compiler-backend-runtime-functions-for-executable
        (& features)
        false
        false)]
    [windows : String
      (runtime_windows.compiler-backend-runtime-functions-for-executable
        (& features)
        false
        true)]
    (test.assert-true
      (and
        (string.contains
          (& linux)
          "jnz .L_tl_region_reset_find\n.L_tl_region_reset_invalid:\n    jmp tl_region_abort\n")
        (string.contains
          (& linux)
          "syscall\n    movq %r10, %r9\n    jmp .L_tl_region_reset_drop_newer\n"))
      "Linux reset branches directly after a failed search or unmap")
    (test.assert-true
      (and
        (string.contains
          (& windows)
          "call tl_windows_allocation_abort\n.L_tl_alloc_abort:")
        (string.contains
          (& windows)
          "jnz .L_tl_region_reset_win_find\n.L_tl_region_reset_win_invalid:")
        (string.contains (& windows) "incq %rbx\n.L_tl_argv_copy:"))
      "Windows emits allocation, reset and argv fallthroughs directly")))

(define (compiler-x64-template-tests-main) : i64
  (let
    [at : i64 0]
    [event-count : i64 0]
    [event-bytes : i64 0]
    [reset-variants : i64 0]
    [pinned-payloads : i64 0]
    [unpinned-assembly : i64 0]
    [events-valid : bool true]
    (begin
      (test.assert-i64-eq
        (catalog.compiler-x64-template-catalog-int-range "811039507" 0 9)
        811039507
        "catalog integer parser respects an exact positive field bound")
      (test.assert-i64-eq
        (catalog.compiler-x64-template-catalog-int-range "-1" 0 2)
        -1
        "catalog integer parser accepts the dynamic-payload sentinel")
      (test.assert-i64-eq
        (catalog.compiler-x64-template-catalog-int-range "18:NativeEntry" 0 2)
        18
        "catalog integer parser stops at the explicit enum-tag bound")
      (test.assert-i64-eq
        (catalog.compiler-x64-template-catalog-row-end "811039507\r\nnext" 0)
        9
        "catalog row end excludes a Windows checkout carriage return")
      (while (and events-valid (< at 78))
        (let
          [id : x64.CompilerX64ExecutableTemplateId
            (unsafe
              (ptr-read
                (ptr-cast
                  (ptr-addr-of at)
                  : (Ptr x64.CompilerX64ExecutableTemplateId))))]
          [gate : catalog.CompilerX64ExecutableTemplateGate
            (catalog.compiler-x64-template-registry-gate id)]
          [row : x64_evidence.CompilerX64ExecutableTemplate
            (x64_evidence.compiler-x64-template-registry-row id)]
          [parsed-events : x64_events.CompilerX64TemplateEventSeq
            (x64_events.compiler-x64-template-events row.events)]
          [event-at : i64 0]
          (test.assert-i64-eq
            (x64.compiler-x64-template-enum-tag gate.target)
            (x64.compiler-x64-template-enum-tag row.target)
            "emission gate target matches detailed evidence")
          (test.assert-i64-eq
            (x64.compiler-x64-template-enum-tag gate.render-kind)
            (x64.compiler-x64-template-enum-tag row.render-kind)
            "emission gate render kind matches detailed evidence")
          (test.assert-i64-eq
            gate.expected-rendered-size
            row.expected-rendered-size
            "emission gate size matches detailed evidence")
          (test.assert-i64-eq
            gate.expected-rendered-hash
            row.expected-rendered-hash
            "emission gate hash matches detailed evidence")
          (test.assert-true
            (and
              (> (string.string-length (& row.producer)) 0)
              (> (string.string-length (& row.entry-anchor)) 0)
              (> (string.string-length (& row.end-anchor)) 0)
              (=
                (x64.compiler-x64-template-enum-tag row.target)
                (x64.compiler-x64-template-enum-tag row.abi)))
            "every row names its producer and anchors, and its ABI fits its target")
          (+= event-count row.event-count)
          (+= event-bytes (string.string-length (& row.events)))
          (when
            (string.eq row.end-anchor "tl_region_reset:end")
            (+= reset-variants 1)
            (test.assert-true
              (and
                (string.eq row.entry-anchor "tl_region_reset")
                (string.eq row.interior-anchors ""))
              "region reset entry is anchored"))
          (if (>= row.expected-rendered-size 0)
            (begin
              (+= pinned-payloads 1)
              (when (< row.expected-rendered-hash 0) (set! events-valid false)))
            (+= unpinned-assembly 1))
          (while (and events-valid (< event-at row.event-count))
            (match (x64_events.compiler-x64-template-event-ref
              (& parsed-events)
              event-at)
              [(Ok _) unit]
              [(Err _) (set! events-valid false)])
            (+= event-at 1))
          (+= at 1)))
      (test.assert-i64-eq at 78 "closed executable-template row count")
      (test.assert-i64-eq
        reset-variants
        16
        "all Linux and Windows region reset variants")
      (test.assert-i64-eq
        event-count
        5220
        "reviewed ordered control/frame event count")
      (test.assert-i64-eq
        event-bytes
        30190
        "reviewed event-transcript byte count")
      (test.assert-i64-eq
        pinned-payloads
        74
        "fixed assembly payloads are pinned")
      (test.assert-i64-eq
        unpinned-assembly
        4
        "dynamic compiler entry fragments remain caller-identified")
      (test.assert-true
        events-valid
        "every event token parses into a closed event kind")
      (cfg
        (any compiler-arena-debug test)
        (begin
          (compiler-x64-template-test-runtime-variants false false false false)
          (compiler-x64-template-test-runtime-variants false true false false)
          (compiler-x64-template-test-runtime-variants true false false false)
          (compiler-x64-template-test-runtime-variants true false true false)
          (compiler-x64-template-test-runtime-variants true true true true))
        (begin
          (compiler-x64-template-test-runtime-variants false false false false)
          (compiler-x64-template-test-runtime-variants true false true true)))
      (let
        [windows-bundle : x64_evidence.CompilerX64ExecutableTemplate
          (x64_evidence.compiler-x64-template-registry-row
            (WindowsRuntimeLibcShim))]
        (test.assert-i64-eq
          (compiler-x64-template-test-event-count-kind
            windows-bundle.events
            (ExternalContextSwitch))
          1
          "assembly startup records SwitchToFiber as context transfer")
        (test.assert-i64-eq
          (compiler-x64-template-test-event-count-kind
            windows-bundle.events
            (ExternalCallbackEntry))
          2
          "assembly startup records both external callbacks")
        (test.assert-true
          (and
            (string.contains
              (& windows-bundle.interior-anchors)
              ".L_tl_main_fiber")
            (string.eq windows-bundle.end-anchor "tl_boot_off"))
          "Windows assembly bundle pins its local callback range anchors")
        (test.assert-true
          (>
            (compiler-x64-template-test-event-count-kind
              windows-bundle.events
              (HardwareReturn))
            0)
          "Windows assembly bundle records hardware returns"))
      (let
        [payload : String
          (runtime_linux.compiler-backend-runtime-memcpy-functions)]
        [matching : catalog.CompilerX64ExecutableTemplateGate
          (catalog.compiler-x64-template-registry-gate (LinuxRuntimeMemcpy))]
        [changed : catalog.CompilerX64ExecutableTemplateGate
          (catalog.compiler-x64-template-registry-gate (LinuxRuntimeMemcpy))]
        [same-size-change : catalog.CompilerX64ExecutableTemplateGate
          (catalog.compiler-x64-template-registry-gate (LinuxRuntimeMemcpy))]
        [mutated : String
          (string.replace
            (runtime_linux.compiler-backend-runtime-memcpy-functions)
            "tl_memcpy_fwd:"
            "xl_memcpy_fwd:")]
        (+= changed.expected-rendered-size 1)
        (test.assert-true
          (catalog.compiler-x64-template-rendered-payload-valid?
            matching
            (& payload))
          "registered payload size and hash accept the reviewed renderer")
        (test.assert-true
          (not
            (catalog.compiler-x64-template-rendered-payload-valid?
              changed
              (& payload)))
          "payload size drift fails the reviewed ratchet")
        (test.assert-i64-eq
          (string.string-length (& mutated))
          (string.string-length (& payload))
          "same-size payload mutation fixture")
        (test.assert-true
          (not
            (catalog.compiler-x64-template-rendered-payload-valid?
              same-size-change
              (& mutated)))
          "same-size payload byte drift fails the reviewed hash"))
      (let
        [linux-row : catalog.CompilerX64ExecutableTemplateGate
          (catalog.compiler-x64-template-registry-gate (LinuxRuntimeMemcpy))]
        [linux-row-wrong-target : catalog.CompilerX64ExecutableTemplateGate
          (catalog.compiler-x64-template-registry-gate (LinuxRuntimeMemcpy))]
        (test.assert-true
          (catalog.compiler-x64-template-row-valid-for?
            linux-row
            (LinuxX64)
            (Assembly))
          "matching target and render kind admit the row")
        (test.assert-true
          (not
            (catalog.compiler-x64-template-row-valid-for?
              linux-row-wrong-target
              (WindowsX64)
              (Assembly)))
          "target mismatch fails closed"))
      (let
        [unknown : x64_events.CompilerX64TemplateEventSeq
          (x64_events.compiler-x64-template-events "Q:context-restore")]
        [unsupported-empty : x64_events.CompilerX64TemplateEventSeq
          (x64_events.compiler-x64-template-events "O")]
        [unsupported-named : x64_events.CompilerX64TemplateEventSeq
          (x64_events.compiler-x64-template-events "O:RtlRestoreContext")]
        (match (x64_events.compiler-x64-template-event-ref (& unknown) 0)
          [(Err _) unit]
          [_ (test.assert-true false "unknown event family must fail")])
        (match (x64_events.compiler-x64-template-event-ref
          (& unsupported-empty)
          0)
          [(Err _) unit]
          [_
            (test.assert-true
              false
              "unsupported event requires exact provenance")])
        (match (x64_events.compiler-x64-template-event-ref
          (& unsupported-named)
          0)
          [(Ok event)
            (test.assert-true
              (compiler-x64-template-test-kind-eq? event.kind (Unsupported))
              "named unsupported operation remains explicitly unknown")]
          [_ (test.assert-true false "named unsupported event must parse")]))
      42)))

(test
  compiler-x64-executable-template-registry
  (test.assert-i64-eq
    (compiler-x64-template-tests-main)
    42
    "x64 executable template registry self-test"))