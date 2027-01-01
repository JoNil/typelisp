;# System import providers shared by the Windows profile and PE resolver.
(import native_link_manifest_types as n)
(import compiler_runtime_bindings as runtime)
(import stdlib.iterator)
(import stdlib.string)

;; Additional kernel32 functions declared by the Windows stdlib, CLI, TLCI
;; runtime and native test fixtures.
(define stdlib-kernel-functions : (Array String 127)
  (array
    "AcquireSRWLockExclusive"
    "AllocConsole"
    "AreFileApisANSI"
    "AssignProcessToJobObject"
    "CancelIoEx"
    "CloseHandle"
    "CompareStringOrdinal"
    "ConnectNamedPipe"
    "CreateDirectoryA"
    "CreateDirectoryW"
    "CreateEventA"
    "CreateEventW"
    "CreateFileA"
    "CreateFileMappingW"
    "CreateFileW"
    "CreateJobObjectA"
    "CreateJobObjectW"
    "CreateNamedPipeW"
    "CreatePipe"
    "CreateProcessA"
    "CreateProcessW"
    "CreateSemaphoreA"
    "CreateSymbolicLinkA"
    "CreateThread"
    "DeleteFileA"
    "DeleteFileW"
    "DeleteProcThreadAttributeList"
    "DeviceIoControl"
    "DuplicateHandle"
    "FindClose"
    "FindFirstFileA"
    "FindFirstFileW"
    "FindNextFileA"
    "FindNextFileW"
    "FlushFileBuffers"
    "FreeConsole"
    "FreeEnvironmentStringsA"
    "FreeLibrary"
    "GenerateConsoleCtrlEvent"
    "GetACP"
    "GetActiveProcessorCount"
    "GetConsoleCP"
    "GetCurrentDirectoryA"
    "GetCurrentProcess"
    "GetCurrentProcessId"
    "GetCurrentThreadId"
    "GetEnvironmentStringsA"
    "GetExitCodeProcess"
    "GetFileAttributesA"
    "GetFileAttributesExA"
    "GetFileAttributesExW"
    "GetFileAttributesW"
    "GetFileInformationByHandle"
    "GetFileInformationByHandleEx"
    "GetFileSizeEx"
    "GetFileType"
    "GetFinalPathNameByHandleW"
    "GetFullPathNameW"
    "GetHandleInformation"
    "GetModuleFileNameW"
    "GetModuleHandleW"
    "GetNamedPipeServerProcessId"
    "GetNamedPipeServerSessionId"
    "GetOverlappedResult"
    "GetProcAddress"
    "GetProcessHandleCount"
    "GetProcessHeap"
    "GetProcessIoCounters"
    "GetSystemDirectoryW"
    "GetSystemTimeAsFileTime"
    "GetTempFileNameA"
    "GetTempPathA"
    "GetTickCount64"
    "GetVolumeInformationByHandleW"
    "HeapAlloc"
    "HeapFree"
    "InitializeProcThreadAttributeList"
    "IsProcessInJob"
    "LoadLibraryA"
    "LoadLibraryExW"
    "LockFileEx"
    "MapViewOfFile"
    "MoveFileExA"
    "MoveFileExW"
    "MultiByteToWideChar"
    "OpenProcess"
    "ProcessIdToSessionId"
    "QueryInformationJobObject"
    "QueryPerformanceFrequency"
    "ReOpenFile"
    "ReadFile"
    "ReleaseSRWLockExclusive"
    "ReleaseSemaphore"
    "RemoveDirectoryA"
    "RemoveDirectoryW"
    "ResumeThread"
    "RtlCaptureContext"
    "RtlCaptureStackBackTrace"
    "RtlLookupFunctionEntry"
    "RtlVirtualUnwind"
    "SetConsoleCtrlHandler"
    "SetCurrentDirectoryA"
    "SetEndOfFile"
    "SetEnvironmentVariableA"
    "SetEvent"
    "SetFileAttributesA"
    "SetFileInformationByHandle"
    "SetFilePointerEx"
    "SetHandleInformation"
    "SetInformationJobObject"
    "SetLastError"
    "SetNamedPipeHandleState"
    "Sleep"
    "SwitchToThread"
    "TerminateJobObject"
    "TerminateProcess"
    "TlsGetValue"
    "TlsSetValue"
    "UnlockFileEx"
    "UnmapViewOfFile"
    "UpdateProcThreadAttribute"
    "VirtualProtect"
    "VirtualQuery"
    "WaitForMultipleObjects"
    "WaitForSingleObject"
    "WaitNamedPipeW"
    "WideCharToMultiByte"))
(define stdlib-ntdll-functions
  (array
    "NtClose"
    "NtEnumerateKey"
    "NtMapViewOfSection"
    "NtOpenKeyEx"
    "NtQueryValueKey"
    "NtSetInformationFile"
    "RtlFormatCurrentUserKeyPath"
    "RtlFreeUnicodeString"))

(define (binding-dll [text : (& str)] [at : i64] [end : i64]) : String
  (unless
    (string.eq
      (runtime.compiler-runtime-binding-field text at end 0)
      "windows-x86_64")
    (return ""))
  (match (runtime.compiler-runtime-binding-field text at end 3)
    ["kernel32.lib" "kernel32.dll"]
    ["ntdll.lib" "ntdll.dll"]
    [_ ""]))

(define (windows-system-imports-from-bindings [text : (& str)]) : (__tl_dyn-array
    n.SystemImport)
  (let
    [length (string.string-length text)]
    [count
      (+
        (array-length stdlib-kernel-functions)
        (array-length stdlib-ntdll-functions))]
    [at : i64 0]
    (while (< at length)
      (let
        [end (runtime.compiler-runtime-binding-line-end text at)]
        [dll (binding-dll text at end)]
        (when (not (string.eq (& dll) "")) (+= count 1))
        (set! at (+ end 1))))
    (let
      [imports (__tl_make-array n.SystemImport count)]
      [index : i64 0]
      (set! at 0)
      (while (< at length)
        (let
          [end (runtime.compiler-runtime-binding-line-end text at)]
          [dll (binding-dll text at end)]
          (when
            (not (string.eq (& dll) ""))
            (set!
              (array-ref imports index)
              (n.SystemImport
                (runtime.compiler-runtime-binding-field text at end 1)
                dll))
            (+= index 1))
          (set! at (+ end 1))))
      (for [i (iterator.range 0 (array-length stdlib-kernel-functions))]
        (set!
          (array-ref imports (+ index i))
          (n.SystemImport
            (string.copy (& (array-ref stdlib-kernel-functions i)))
            "kernel32.dll")))
      (+= index (array-length stdlib-kernel-functions))
      (for [i (iterator.range 0 (array-length stdlib-ntdll-functions))]
        (set!
          (array-ref imports (+ index i))
          (n.SystemImport
            (string.copy (& (array-ref stdlib-ntdll-functions i)))
            "ntdll.dll")))
      imports)))

(define (windows-system-imports) : (__tl_dyn-array n.SystemImport)
  (windows-system-imports-from-bindings
    (& runtime.compiler-runtime-bindings-text)))

;; Exact 12-symbol freestanding Windows runtime import boundary (#7423):
;; 11 kernel32.dll functions plus ntdll.dll NtCreateFile. No other ntdll or
;; DLL symbol is admitted on the freestanding Windows external-link contract.
(define freestanding-kernel32-allowlist : (Array String 11)
  (array
    "ConvertThreadToFiber"
    "CreateFiberEx"
    "ExitProcess"
    "GetCommandLineA"
    "GetStdHandle"
    "SetThreadStackGuarantee"
    "SetUnhandledExceptionFilter"
    "SwitchToFiber"
    "VirtualAlloc"
    "VirtualFree"
    "WriteFile"))

(define (freestanding-core-import? [dll : (& str)] [symbol : (& str)]) : bool
  (cond
    [(string.eq dll "kernel32.dll")
      (any? [i
        (iterator.range 0 (array-length freestanding-kernel32-allowlist))]
        (string.eq symbol (& (array-ref freestanding-kernel32-allowlist i))))]
    [(string.eq dll "ntdll.dll") (string.eq symbol "NtCreateFile")]
    [else false]))