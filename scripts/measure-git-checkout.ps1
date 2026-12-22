# Opt-in paired package-checkout cost benchmark; scratch only under target/exp.

param(
  [Parameter(Mandatory = $true)][string]$Compiler,
  [string]$Git = '',
  [int]$Repeats = 5,
  [int]$TimeoutSeconds = 600,
  [switch]$SkipHostReference
)

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'
if (-not ($IsWindows -or $IsLinux)) {
  throw 'supports Linux and Windows only'
}
if ($Repeats -lt 1 -or $TimeoutSeconds -lt 1) {
  throw 'Repeats and TimeoutSeconds must be positive'
}

$Exe = if ($IsWindows) { '.exe' } else { '' }
$Target = if ($IsWindows) { 'windows-x86_64' } else { 'linux-x86_64' }
$TimeoutMs = $TimeoutSeconds * 1000
$RepoRoot = (Resolve-Path (Join-Path $PSScriptRoot '..')).Path

function Resolve-InputPath([string]$Path, [string]$Base) {
  $trimmed = $Path.Trim()
  if ([IO.Path]::IsPathRooted($trimmed)) {
    return [IO.Path]::GetFullPath($trimmed)
  }
  return [IO.Path]::GetFullPath((Join-Path $Base $trimmed))
}

$Compiler = Resolve-InputPath $Compiler $PWD.Path
if (-not (Test-Path -LiteralPath $Compiler -PathType Leaf)) {
  throw "compiler not found: $Compiler"
}
if (-not $Git) {
  $found = Get-Command git -ErrorAction SilentlyContinue
  if (-not $found) {
    throw 'git is required only as the local upload-pack fixture server'
  }
  $Git = $found.Source
} else {
  $Git = Resolve-InputPath $Git $PWD.Path
}
if (-not (Test-Path -LiteralPath $Git -PathType Leaf)) {
  throw "git fixture/reference executable not found: $Git"
}

$TimeExe = $null
if ($IsLinux) {
  $timeCandidates = @()
  $timeCommand = Get-Command time -CommandType Application -ErrorAction SilentlyContinue | Select-Object -First 1
  if ($timeCommand) {
    $timeCandidates += [IO.Path]::GetFullPath($timeCommand.Source)
  }
  $timeCandidates += @('/usr/bin/time', (Join-Path $HOME '.local/bin/time'))
  foreach ($candidate in $timeCandidates) {
    if (Test-Path -LiteralPath $candidate -PathType Leaf) {
      $TimeExe = [IO.Path]::GetFullPath($candidate)
      break
    }
  }
  if (-not $TimeExe) {
    throw 'GNU time is required on Linux (e.g. /usr/bin/time)'
  }
}

$PwshExe = [System.Diagnostics.Process]::GetCurrentProcess().MainModule.FileName
$Scratch = Join-Path $RepoRoot ("target/exp/gcm/" + [guid]::NewGuid().ToString('N').Substring(0, 8))
$Tmp = Join-Path $Scratch 'tmp'
$HomeDir = Join-Path $Scratch 'home'
$ServerRoot = Join-Path $Scratch 'srv'
$EmptyGitConfig = Join-Path $Scratch 'empty.gitconfig'
$EnvExe = if ($IsLinux) { (Get-Command env).Source } else { $null }
foreach ($dir in @('tmp', 'home', 'bin', 'srv/config/typelisp', 'srv/git/bench', 'p', 'c', 'plat')) {
  [IO.Directory]::CreateDirectory((Join-Path $Scratch $dir)) | Out-Null
}
[IO.File]::WriteAllText($EmptyGitConfig, '', [Text.UTF8Encoding]::new($false))

$script:Checks = 0
$script:ServerProc = $null
$script:ServerOutTask = $null
$script:ServerErrTask = $null
$AllocationPattern = 'git-checkout-alloc\|status=(-?\d+)\|alloc_total_delta=(-?\d+)\|alloc_live_delta=(-?\d+)\|alloc_peak_delta=(-?\d+)'
$AllocationLimitPattern = 'attempting to allocate ([0-9]+) over limit ([0-9]+)'
$AllocationProbeStartLimit = [int64]4096
$AllocationProbeCeilingBytes = [int64]1073741824
$AllocationProbeMaxAttempts = 16
# The peak-read control child writes one byte in every page of this many bytes.
$PeakControlBytes = [int64]67108864
# The Linux kernel batches resident-page counts per CPU, so GNU time can miss a
# few hundred KiB of them. The Windows counter must cover every touched byte.
$PeakControlFloor = if ($IsWindows) { $PeakControlBytes } else { $PeakControlBytes - 8MB }
$script:HostGitVersion = ''

function Assert-ScratchPath([string]$Path) {
  $full = [IO.Path]::GetFullPath($Path)
  $root = [IO.Path]::GetFullPath($Scratch).TrimEnd(
    [IO.Path]::DirectorySeparatorChar,
    [IO.Path]::AltDirectorySeparatorChar
  )
  $comparison = if ($IsWindows) {
    [StringComparison]::OrdinalIgnoreCase
  } else {
    [StringComparison]::Ordinal
  }
  $prefix = $root + [IO.Path]::DirectorySeparatorChar
  if (-not ($full.Equals($root, $comparison) -or $full.StartsWith($prefix, $comparison))) {
    throw "path escapes scratch: $Path"
  }
  return $full
}

function Get-CleanEnv([hashtable]$Overrides) {
  $envMap = @{}
  foreach ($item in [Environment]::GetEnvironmentVariables().GetEnumerator()) {
    $key = [string]$item.Key
    if ($key -match '^(?i)(TYPELISP_|GIT_|PWD$|OLDPWD$|(http|https|all|no)_proxy$)') {
      continue
    }
    $envMap[$key] = [string]$item.Value
  }
  if (-not $envMap.ContainsKey('PATH') -and $env:PATH) {
    $envMap['PATH'] = $env:PATH
  }
  if ($IsWindows -and -not $Overrides.ContainsKey('TEMP')) {
    $Overrides['TEMP'] = $Tmp
    $Overrides['TMP'] = $Tmp
    $Overrides['USERPROFILE'] = $HomeDir
  }
  foreach ($key in $Overrides.Keys) {
    $envMap[$key] = [string]$Overrides[$key]
  }
  return $envMap
}

function Get-NativeEnv([string]$ConfigRoot) {
  $envMap = @{
    PATH = ''
    HOME = $HomeDir
    TMPDIR = $Tmp
    LC_ALL = 'C'
    TZ = 'UTC'
    XDG_CONFIG_HOME = $ConfigRoot
    APPDATA = $ConfigRoot
  }
  if ($IsWindows) {
    foreach ($key in @('SystemRoot', 'SystemDrive', 'WINDIR', 'ComSpec', 'PATHEXT')) {
      $value = [Environment]::GetEnvironmentVariable($key)
      if ($value) {
        $envMap[$key] = $value
      }
    }
    $envMap['TEMP'] = $Tmp
    $envMap['TMP'] = $Tmp
    $envMap['USERPROFILE'] = $HomeDir
    $envMap['LOCALAPPDATA'] = $HomeDir
  }
  return $envMap
}

function Get-GitEnv([bool]$AllowHttp) {
  $envMap = @{
    PATH = $env:PATH
    HOME = $HomeDir
    TMPDIR = $Tmp
    LC_ALL = 'C'
    TZ = 'UTC'
    GIT_CONFIG_NOSYSTEM = '1'
    GIT_CONFIG_GLOBAL = $EmptyGitConfig
    GIT_TERMINAL_PROMPT = '0'
    GIT_AUTHOR_NAME = 'C407 Fixture'
    GIT_AUTHOR_EMAIL = 'c407@example.invalid'
    GIT_COMMITTER_NAME = 'C407 Fixture'
    GIT_COMMITTER_EMAIL = 'c407@example.invalid'
    GIT_AUTHOR_DATE = '2000-01-01T00:00:00+0000'
    GIT_COMMITTER_DATE = '2000-01-01T00:00:00+0000'
  }
  if ($AllowHttp) {
    $envMap['GIT_ALLOW_PROTOCOL'] = 'http'
  }
  return Get-CleanEnv $envMap
}

function Check([bool]$Condition, [string]$Message) {
  $script:Checks++
  if (-not $Condition) {
    throw "verification failed: $Message"
  }
}

function Assert-Exit([object]$Result, [string]$Label) {
  if ($Result.ExitCode -ne 0) {
    $tail = ($Result.Stderr + "`n" + $Result.Stdout).Trim()
    if ($tail.Length -gt 1600) {
      $tail = $tail.Substring($tail.Length - 1600)
    }
    throw "$Label exited $($Result.ExitCode): $tail"
  }
}

function Get-Median {
  param([object[]]$Values, [int]$Digits)
  if ($null -eq $Values -or $Values.Count -eq 0) {
    return $null
  }
  $sorted = @($Values | ForEach-Object { [double]$_ } | Sort-Object)
  $mid = [int][math]::Floor($sorted.Count / 2)
  if ($sorted.Count % 2 -eq 1) {
    $median = [double]$sorted[$mid]
  } else {
    $median = ([double]$sorted[$mid - 1] + [double]$sorted[$mid]) / 2.0
  }
  if ($Digits -eq 0) {
    return [int64][math]::Round($median)
  }
  return [math]::Round($median, $Digits)
}

function Write-Utf8([string]$Path, [string]$Text) {
  $full = Assert-ScratchPath $Path
  [IO.Directory]::CreateDirectory([IO.Path]::GetDirectoryName($full)) | Out-Null
  [IO.File]::WriteAllText($full, $Text, [Text.UTF8Encoding]::new($false))
}

function Get-Sha256([byte[]]$Bytes) {
  return [Convert]::ToHexString([Security.Cryptography.SHA256]::HashData($Bytes)).ToLowerInvariant()
}

function Get-FileSha256([string]$Path) {
  return (Get-FileHash -LiteralPath $Path -Algorithm SHA256).Hash.ToLowerInvariant()
}

function Get-ContentDigest([string]$Root, [string[]]$Exclude) {
  $rootFull = [IO.Path]::GetFullPath($Root).TrimEnd(
    [IO.Path]::DirectorySeparatorChar,
    [IO.Path]::AltDirectorySeparatorChar
  )
  $files = [Collections.Generic.List[string]]::new()
  foreach ($file in Get-ChildItem -LiteralPath $rootFull -Recurse -File -Force) {
    $rel = $file.FullName.Substring($rootFull.Length + 1).Replace('\', '/')
    if ($Exclude -notcontains $rel.Split('/')[0] -and $Exclude -notcontains $rel) {
      $files.Add($rel)
    }
  }
  $files.Sort([StringComparer]::Ordinal)
  $lines = [Text.StringBuilder]::new()
  foreach ($rel in $files) {
    $data = [IO.File]::ReadAllBytes((Join-Path $rootFull $rel))
    [void]$lines.Append("$rel`0$($data.Length)`0$(Get-Sha256 $data)`n")
  }
  return Get-Sha256 ([Text.Encoding]::UTF8.GetBytes($lines.ToString()))
}

function New-ProcessStartInfo(
  [string]$ExePath,
  [string[]]$ArgList,
  [string]$Cwd,
  [hashtable]$EnvMap
) {
  $psi = [System.Diagnostics.ProcessStartInfo]::new()
  $psi.FileName = $ExePath
  $psi.UseShellExecute = $false
  $psi.WorkingDirectory = $Cwd
  $psi.RedirectStandardOutput = $true
  $psi.RedirectStandardError = $true
  foreach ($arg in $ArgList) {
    $psi.ArgumentList.Add([string]$arg)
  }
  $psi.Environment.Clear()
  foreach ($key in $EnvMap.Keys) {
    $psi.Environment[[string]$key] = [string]$EnvMap[$key]
  }
  return $psi
}

function Stop-ProcessTree([System.Diagnostics.Process]$Process) {
  $errorMessage = $null
  try {
    if (-not $Process.HasExited) {
      $Process.Kill($true)
      if (-not $Process.WaitForExit(5000)) {
        $errorMessage = 'process tree did not exit after kill'
      }
    }
  } catch {
    $errorMessage = $_.Exception.Message
  }
  return $errorMessage
}

function Read-GnuTimePeak([string]$Path) {
  if (-not (Test-Path -LiteralPath $Path -PathType Leaf)) {
    throw 'GNU time %M report missing'
  }
  $text = [string](@([IO.File]::ReadAllLines($Path) | Where-Object { $_.Trim() }) | Select-Object -Last 1)
  [int64]$kib = 0
  if (-not [int64]::TryParse($text.Trim(), [ref]$kib) -or $kib -gt ([int64]::MaxValue / 1024)) {
    throw "GNU time %M is not a valid size: $text"
  }
  return [int64]($kib * 1024)
}

if ($IsWindows) {
  Add-Type -Namespace TypeLisp -Name PeakApi -MemberDefinition @'
[DllImport("psapi.dll", SetLastError = true)]
public static extern bool GetProcessMemoryInfo(IntPtr process, [In, Out] ulong[] counters, uint size);
'@
}

# PROCESS_MEMORY_COUNTERS is nine 8-byte words on x64: cb and PageFaultCount
# share the first, and PeakWorkingSetSize is the second.
function Read-WindowsPeak([IntPtr]$Handle) {
  $counters = [uint64[]]::new(9)
  $counters[0] = 72
  if (-not [TypeLisp.PeakApi]::GetProcessMemoryInfo($Handle, $counters, 72)) {
    throw "GetProcessMemoryInfo failed with error $([Runtime.InteropServices.Marshal]::GetLastWin32Error())"
  }
  return [int64]$counters[1]
}

# Reads an exited child's peak once: the kernel counter behind its still open
# Windows handle, or GNU time's wait4 report. A failed read has no Bytes.
function Read-ExitedPeak([IntPtr]$Handle, [string]$TimeReport) {
  try {
    [int64]$peak = if ($IsWindows) { Read-WindowsPeak $Handle } else { Read-GnuTimePeak $TimeReport }
    if ($peak -le 0) {
      throw "peak memory reading is not positive: $peak"
    }
    return [pscustomobject]@{ Bytes = $peak; Error = $null }
  } catch {
    return [pscustomobject]@{ Bytes = $null; Error = $_.Exception.Message }
  }
}

function Invoke-Child {
  param(
    [string]$ExePath,
    [string[]]$ArgList,
    [string]$Cwd,
    [hashtable]$EnvMap,
    [string]$Label,
    [bool]$Measure = $false,
    [int]$ChildTimeoutMs = $TimeoutMs
  )
  $command = $ExePath
  $arguments = $ArgList
  $timeReport = $null
  if ($Measure -and $IsLinux) {
    $timeId = [guid]::NewGuid().ToString('N').Substring(0, 12)
    $timeReport = Assert-ScratchPath (Join-Path $Scratch "plat/time-$timeId.txt")
    $command = $TimeExe
    $arguments = @('-f', '%M', '-o', $timeReport, '--', $ExePath) + $ArgList
  }

  $psi = New-ProcessStartInfo $command $arguments $Cwd $EnvMap
  $process = [System.Diagnostics.Process]::new()
  $process.StartInfo = $psi
  $stopwatch = [System.Diagnostics.Stopwatch]::StartNew()
  $started = $false
  try {
    if (-not $process.Start()) {
      throw "failed to start $Label"
    }
    $started = $true
    $stdoutTask = $process.StandardOutput.ReadToEndAsync()
    $stderrTask = $process.StandardError.ReadToEndAsync()
    if (-not $process.WaitForExit($ChildTimeoutMs)) {
      throw "$Label timed out after $ChildTimeoutMs ms"
    }
    $stopwatch.Stop()
    $stdout = $stdoutTask.GetAwaiter().GetResult()
    $stderr = $stderrTask.GetAwaiter().GetResult()
    $peakBytes = $null
    if ($Measure) {
      $handle = if ($IsWindows) { $process.Handle } else { [IntPtr]::Zero }
      $peak = Read-ExitedPeak $handle $timeReport
      $peakBytes = $peak.Bytes
      if ($peak.Error) {
        [Console]::Error.WriteLine("$Label peak memory read failed: $($peak.Error)")
      }
    }
    return [pscustomobject]@{
      Id = $process.Id
      ExitCode = $process.ExitCode
      Stdout = $stdout
      Stderr = $stderr
      WallMs = $stopwatch.Elapsed.TotalMilliseconds
      PeakBytes = $peakBytes
    }
  } catch {
    $failure = $_
    $killError = $null
    if ($started) {
      $killError = Stop-ProcessTree $process
    }
    if ($killError) {
      throw "$Label failed: $($failure.Exception.Message); kill failed: $killError"
    }
    throw $failure
  } finally {
    try {
      $process.Dispose()
    } finally {
      if ($timeReport) {
        if (Test-Path -LiteralPath $timeReport -PathType Leaf) {
          [IO.File]::Delete($timeReport)
        }
      }
    }
  }
}

function Invoke-Git([string[]]$GitArguments, [bool]$AllowHttp = $false) {
  $envMap = Get-GitEnv $AllowHttp
  $result = Invoke-Child $Git $GitArguments $RepoRoot $envMap 'git' $false $TimeoutMs
  Assert-Exit $result 'git'
  return $result.Stdout.Trim()
}

# Git for Windows puts cmd\git.exe on PATH, a launcher that starts the real Git
# and would be measured in its place. Git's trace names the process that did the
# work, so a candidate whose trace names another process is a launcher.
function Resolve-RealGit([string]$Found) {
  $result = Invoke-Child $Found @('--exec-path') $RepoRoot (Get-GitEnv $false) 'git exec-path'
  Assert-Exit $result 'git exec-path'
  $execPath = $result.Stdout.Trim()
  $trace = Join-Path $Scratch 'plat/git-trace.json'
  $candidates = @((Join-Path $execPath "../../bin/git$Exe"), (Join-Path $execPath "git$Exe"), $Found)
  foreach ($candidate in $candidates) {
    if (-not (Test-Path -LiteralPath $candidate -PathType Leaf)) {
      continue
    }
    [IO.File]::Delete($trace)
    $envMap = Get-GitEnv $false
    $envMap['GIT_TRACE2_EVENT'] = $trace
    $result = Invoke-Child $candidate @('--version') $RepoRoot $envMap 'git launcher check'
    if ($result.ExitCode -eq 0 -and (Test-Path -LiteralPath $trace -PathType Leaf)) {
      $first = [IO.File]::ReadAllLines($trace)[0] | ConvertFrom-Json -AsHashtable
      if (([string]$first['sid']).EndsWith("-P$($result.Id.ToString('x8'))")) {
        return [IO.Path]::GetFullPath($candidate)
      }
    }
  }
  throw "found only a Git launcher, not the real Git: $($candidates -join ', ')"
}

function Assert-Loopback([string]$Origin) {
  $uri = $null
  if (-not [Uri]::TryCreate($Origin, [UriKind]::Absolute, [ref]$uri)) {
    throw "invalid origin: $Origin"
  }
  $valid = (
    $uri.Scheme -eq 'http' -and
    $uri.Host -eq '127.0.0.1' -and
    $uri.Port -ge 1 -and
    $uri.Port -le 65535 -and
    $uri.AbsolutePath -in @('', '/') -and
    $uri.Query -eq '' -and
    $uri.Fragment -eq ''
  )
  if (-not $valid) {
    throw "refusing non-loopback fixture origin: $Origin"
  }
  return "http://127.0.0.1:$($uri.Port)"
}

$Fixtures = @(
  @{
    name = 'small'
    format = 'sha1'
    commit = 'ed5afc075770a1d8eabc7acc8869494ce50855d1'
    tree = '200a3a7d96720f1866ffb14e61e4b52b9b0c9af3'
    files = 4
    checkout_bytes = 198
    objects = 9
    object_bytes = 638
    entries = 7
    inventory_bytes = 367
    inventory_sha256 = 'f5ccb65b734214897fd69fceab6fa5816a145cc06e5b2145f5afbc0a50d3cd91'
  },
  @{
    name = 'many'
    format = 'sha1'
    commit = '05bc16794a24fa093ba08af527701bbe1b9e182f'
    tree = '224ace5b3a308772c5bc486d0ec226322af433a2'
    files = 771
    checkout_bytes = 65424
    objects = 824
    object_bytes = 94145
    entries = 822
    inventory_bytes = 39535
    inventory_sha256 = 'afa6f98363637561d01d1f50232f22cd05254340cb8d7b687ce7b0c6a74d7884'
  },
  @{
    name = 'large'
    format = 'sha1'
    commit = '9d374ff56fc83781f68499e5059ac836915a3a16'
    tree = 'e2767f8e52c1d88eb791cee4c799f295425b36dd'
    files = 4
    checkout_bytes = 1048722
    objects = 9
    object_bytes = 1049165
    entries = 7
    inventory_bytes = 372
    inventory_sha256 = '50d25ce3857a686c3476e588b344d8c0998a2f1756b0fe376b139569e3c60ce2'
  },
  @{
    name = 'small-sha256'
    format = 'sha256'
    commit = 'b7f100caba07adb2368d30ce029297a7c4c20fedf26e203aec663ebd3e0128f4'
    tree = '0bd1541fa1f83bc7acee94f5d069601d6ca1109b5475582055b50d7251e493f5'
    files = 4
    checkout_bytes = 212
    objects = 9
    object_bytes = 767
    entries = 7
    inventory_bytes = 475
    inventory_sha256 = '043007dc4c7ae5ae5fcbe07dda322de5fcc4506ef8cbd73cb7920b14e26114bb'
  }
)

function New-Fixture([object]$Fixture) {
  $repo = Assert-ScratchPath (Join-Path $ServerRoot "git/bench/$($Fixture.name)")
  [IO.Directory]::CreateDirectory($repo) | Out-Null
  $opts = @('-c', 'core.autocrlf=false', '-c', 'core.eol=lf', '-c', 'core.filemode=true', '-C', $repo)
  Invoke-Git ($opts + @(
    'init', '-q', '--initial-branch=main',
    "--object-format=$($Fixture.format)"
  )) | Out-Null
  $safe = $Fixture.name.Replace('-', '_')
  Write-Utf8 (Join-Path $repo 'typelisp.pkg') (
    "(package (name `"c407_$safe`") (version `"0.1.0`") (kind staticlib))`n"
  )
  Write-Utf8 (Join-Path $repo 'src/lib.tl') (
    ";; C407 fixture $safe, seed=20261221`n" +
    "(define (answer) : i64 $(42 + $safe.Length))`n"
  )
  Write-Utf8 (Join-Path $repo 'tools/run.sh') "#!/bin/sh`nexit 0`n"
  if ($Fixture.name -eq 'many') {
    foreach ($directory in 0..47) {
      foreach ($file in 0..15) {
        $dirText = $directory.ToString('D2')
        $fileText = $file.ToString('D2')
        Write-Utf8 (Join-Path $repo "data/d$dirText/f$fileText.txt") (
          "C407 many-files fixture seed=20261221 d=$dirText f=$fileText " +
          "abcdefghijklmnopqrstuvwxyz0123456789`n"
        )
      }
    }
  } elseif ($Fixture.name -eq 'large') {
    $payloadLine = "C407 fixture seed=20261221 compressible deterministic payload abcdefghijklmnopqrstuvwxyz0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ`n"
    $repeats = [int][math]::Ceiling(1048576 / $payloadLine.Length)
    Write-Utf8 (Join-Path $repo 'assets/payload.txt') (($payloadLine * $repeats).Substring(0, 1048576))
  } else {
    Write-Utf8 (Join-Path $repo 'docs/readme.txt') (
      "C407 small fixture seed=20261221 deterministic text`n"
    )
  }
  Invoke-Git ($opts + @('add', '-A')) | Out-Null
  Invoke-Git ($opts + @('update-index', '--chmod=+x', 'tools/run.sh')) | Out-Null
  Invoke-Git ($opts + @(
    '-c', 'user.name=C407 Fixture',
    '-c', 'user.email=c407@example.invalid',
    '-c', 'commit.gpgsign=false',
    'commit', '-q', '-m', "c407 fixture $($Fixture.name) seed=20261221"
  )) | Out-Null
  Check ((Invoke-Git ($opts + @('rev-parse', 'HEAD'))) -eq $Fixture.commit) "$($Fixture.name) commit"
  Check ((Invoke-Git ($opts + @('rev-parse', 'HEAD^{tree}'))) -eq $Fixture.tree) "$($Fixture.name) tree"
  $mode = (Invoke-Git ($opts + @('ls-tree', 'HEAD', '--', 'tools/run.sh'))).Substring(0, 6)
  Check ($mode -eq '100755') "$($Fixture.name) executable mode"

  $bytes = [int64]0
  $count = 0
  foreach ($file in Get-ChildItem -LiteralPath $repo -Recurse -File -Force) {
    $top = $file.FullName.Substring($repo.Length + 1).Split([IO.Path]::DirectorySeparatorChar)[0]
    if ($top -eq '.git') {
      continue
    }
    $bytes += $file.Length
    $count++
  }
  Check ($count -eq $Fixture.files -and $bytes -eq $Fixture.checkout_bytes) "$($Fixture.name) checkout size"
  return [pscustomobject]@{
    Fx = $Fixture
    Repo = $repo
    Digest = Get-ContentDigest $repo @('.git')
  }
}

function Get-FetchArgs([string]$Manifest, [string]$Mode, [bool]$Events) {
  $fetchArgs = @('fetch', '--manifest-path', $Manifest, '--target', $Target)
  if ($Mode -eq 'cold') {
    $fetchArgs += '--update-lock'
  } else {
    $fetchArgs += @('--locked', '--offline')
  }
  if ($Events) {
    $fetchArgs += @('--message-format', 'json')
  }
  return $fetchArgs
}

function Get-CloneArgs([object]$Fixture, [string]$Origin, [string]$Dest) {
  return @(
    '-c', 'protocol.version=2',
    '-c', 'core.autocrlf=false',
    '-c', 'core.eol=lf',
    'clone', '--depth', '1', '--no-tags', '--single-branch',
    '--branch', 'main',
    "$Origin/bench/$($Fixture.name).git",
    $Dest
  )
}

function New-NativeProject([string]$Dir, [string]$FixtureName) {
  $project = Assert-ScratchPath $Dir
  [IO.Directory]::CreateDirectory($project) | Out-Null
  Write-Utf8 (Join-Path $project 'typelisp.pkg') (
    "(package`n" +
    "  (name `"checkout_root`")`n" +
    "  (version `"0.1.0`")`n" +
    "  (kind bin)`n" +
    "  (dependencies`n" +
    "    (dep (github `"bench/$FixtureName`" (branch `"main`")))))`n"
  )
  Write-Utf8 (Join-Path $project 'src/main.tl') "(define (main) : i64 0)`n"
  return $project
}

function Read-Events([string]$Text) {
  $events = [Collections.Generic.List[object]]::new()
  foreach ($line in ($Text -split "`n")) {
    if ($line.Trim()) {
      $events.Add(($line.Trim() | ConvertFrom-Json -AsHashtable))
    }
  }
  return $events.ToArray()
}

function Get-NativeCacheInfo([string]$Project, [object]$Fixture) {
  $slotUrl = "https://github.com/bench/$($Fixture.name).git#$($Fixture.commit)"
  $slotId = Get-Sha256 ([Text.Encoding]::UTF8.GetBytes($slotUrl))
  $entry = Join-Path $Project "target/typelisp/cache/packages/v2/git/$slotId"
  $inventoryPath = Join-Path $entry '.typelisp-cache-inventory'
  Check (Test-Path -LiteralPath $entry -PathType Container) "$($Fixture.name) cache entry"
  Check (Test-Path -LiteralPath $inventoryPath -PathType Leaf) "$($Fixture.name) cache inventory"
  $inventoryBytes = ([IO.FileInfo]::new($inventoryPath)).Length
  $inventorySha = Get-FileSha256 $inventoryPath
  Check ($inventoryBytes -eq $Fixture.inventory_bytes) "$($Fixture.name) inventory bytes"
  Check ($inventorySha -eq $Fixture.inventory_sha256) "$($Fixture.name) inventory sha"
  $entryBytes = [int64]0
  foreach ($file in Get-ChildItem -LiteralPath $entry -Recurse -File -Force) {
    $entryBytes += $file.Length
  }
  return [pscustomobject]@{
    InventoryBytes = $inventoryBytes
    InventorySha256 = $inventorySha
    EntryBytes = $entryBytes
    Digest = Get-ContentDigest $entry @(
      '.typelisp-cache-commit',
      '.typelisp-cache-inventory',
      '.typelisp-cache-complete',
      'typelisp-cache-entry.txt'
    )
  }
}

function Get-NativeTerminal([object[]]$Events, [object]$Fixture, [string]$Mode) {
  $invocations = @($Events | Where-Object { $_.kind -eq 'git-invocation' })
  Check ($invocations.Count -eq 0) "$($Fixture.name) $Mode git-invocation"
  $status = @($Events | Where-Object { $_.kind -eq 'command-status' })
  Check ($status.Count -eq 1 -and $status[0].exit_code -eq 0) "$($Fixture.name) $Mode command-status"
  $acquisitions = @($Events | Where-Object { $_.kind -eq 'git-acquisition' })
  $outcomes = @(
    $Events |
      Where-Object { $_.kind -eq 'git-cache' } |
      ForEach-Object { $_.outcome }
  )
  if ($Mode -eq 'cold') {
    $terminal = @($acquisitions | Where-Object { $_.phase -eq 'terminal' })
    Check ($terminal.Count -eq 1 -and $terminal[0].outcome -eq 'success') "$($Fixture.name) cold terminal success"
    $event = $terminal[0]
    Check ($event.protocol -eq 'v2') "$($Fixture.name) cold protocol"
    Check ($event.depth -eq 1) "$($Fixture.name) cold depth"
    Check ($event.object_format -eq $Fixture.format) "$($Fixture.name) cold object format"
    Check ($event.objects -eq $Fixture.objects) "$($Fixture.name) cold objects"
    Check ($event.entries -eq $Fixture.entries) "$($Fixture.name) cold entries"
    Check ($event.inventory_bytes -eq $Fixture.inventory_bytes) "$($Fixture.name) cold inventory"
    Check ([int64]$event.pack_bytes -gt 0) "$($Fixture.name) cold pack bytes"
    Check ([int64]$event.refs -gt 0) "$($Fixture.name) cold refs"
    Check (($outcomes -contains 'miss') -and ($outcomes -contains 'published')) "$($Fixture.name) cold cache outcomes"
    return [pscustomobject]@{
      PackReceivedBytes = [int64]$event.pack_bytes
      Objects = [int64]$event.objects
      Entries = [int64]$event.entries
    }
  }
  Check ($acquisitions.Count -eq 0) "$($Fixture.name) hit acquisition"
  Check ($outcomes.Count -eq 1 -and $outcomes[0] -eq 'hit') "$($Fixture.name) cache hit"
  return [pscustomobject]@{
    PackReceivedBytes = [int64]0
    Objects = [int64]0
    Entries = [int64]0
  }
}

function Get-RequestCount([object]$Server) {
  if (-not (Test-Path -LiteralPath $Server.Requests -PathType Leaf)) {
    return 0
  }
  return @([IO.File]::ReadAllLines($Server.Requests)).Count
}

function Invoke-NativeFetch(
  [object]$Fixture,
  [object]$Server,
  [string]$Project,
  [string]$Mode,
  [string]$ExePath,
  [bool]$Profile
) {
  $manifest = Join-Path $Project 'typelisp.pkg'
  $fetchArgs = Get-FetchArgs $manifest $Mode (-not $Profile)
  $label = "native-$($Fixture.name)-$Mode"
  $result = Invoke-Child $ExePath $fetchArgs $RepoRoot (Get-NativeEnv $Server.Config) $label $true $TimeoutMs
  Assert-Exit $result $label
  return $result
}

function Start-FixtureServer {
  $envMap = Get-GitEnv $false
  $psi = New-ProcessStartInfo (Join-Path $Scratch "bin/refs$Exe") @($Git, $ServerRoot) $RepoRoot $envMap
  $process = [System.Diagnostics.Process]::new()
  $process.StartInfo = $psi
  if (-not $process.Start()) {
    $process.Dispose()
    throw 'failed to start fixture server'
  }
  $script:ServerProc = $process
  $script:ServerOutTask = $process.StandardOutput.ReadToEndAsync()
  $script:ServerErrTask = $process.StandardError.ReadToEndAsync()

  $readyPath = Join-Path $ServerRoot 'ready'
  $deadline = (Get-Date).AddSeconds(20)
  while (-not (Test-Path -LiteralPath $readyPath -PathType Leaf)) {
    if ($process.HasExited) {
      throw "fixture server exited $($process.ExitCode) before ready"
    }
    if ((Get-Date) -gt $deadline) {
      throw 'fixture server ready timeout'
    }
    Start-Sleep -Milliseconds 50
  }

  $configPath = Join-Path $ServerRoot 'config/typelisp/config.json'
  $deadline = (Get-Date).AddSeconds(5)
  while (-not (Test-Path -LiteralPath $configPath -PathType Leaf)) {
    if ((Get-Date) -gt $deadline) {
      throw 'fixture server config missing'
    }
    Start-Sleep -Milliseconds 20
  }
  $config = [IO.File]::ReadAllText($configPath) | ConvertFrom-Json -AsHashtable
  return [pscustomobject]@{
    Root = $ServerRoot
    Config = (Join-Path $ServerRoot 'config')
    Origin = (Assert-Loopback ([string]$config['github-refs-origin']))
    Requests = (Join-Path $ServerRoot 'requests')
  }
}

function Stop-FixtureServer([Collections.Generic.List[string]]$Errors) {
  $process = $script:ServerProc
  if ($null -eq $process) {
    return
  }
  try {
    if (-not $process.HasExited) {
      $process.Kill($true)
      if (-not $process.WaitForExit(5000)) {
        $Errors.Add('fixture server did not exit after kill')
      }
    }
    foreach ($task in @($script:ServerOutTask, $script:ServerErrTask)) {
      if ($task) {
        try {
          $null = $task.GetAwaiter().GetResult()
        } catch {
          $Errors.Add("fixture server stream: $($_.Exception.Message)")
        }
      }
    }
  } catch {
    $Errors.Add("fixture server stop: $($_.Exception.Message)")
  }
  try {
    $process.Dispose()
  } catch {
    $Errors.Add("fixture server dispose: $($_.Exception.Message)")
  }
  $script:ServerProc = $null
  $script:ServerOutTask = $null
  $script:ServerErrTask = $null
}

function Read-KeyValueReport([string]$Path) {
  $props = @{}
  foreach ($line in [IO.File]::ReadAllLines($Path)) {
    $equals = $line.IndexOf('=')
    if ($equals -gt 0) {
      $props[$line.Substring(0, $equals)] = $line.Substring($equals + 1)
    }
  }
  return $props
}

function Get-PlatformRef {
  param(
    [object]$Fixture,
    [object]$Server,
    [string]$Kind,
    [string]$Mode,
    [string]$Project,
    [string]$CloneDir,
    [string]$NativeExe,
    [bool]$Profile,
    [string]$PlatformName
  )
  $report = Assert-ScratchPath (Join-Path $Scratch "plat/$($Fixture.name)-$PlatformName.txt")
  $scope = if ($IsWindows) {
    'windows_job_object_peak_commit'
  } else {
    'linux_cgroup_v2_memory_peak'
  }
  $wrapperMs = ($TimeoutSeconds + 30) * 1000
  $label = "platform-$PlatformName"

  if ($IsLinux) {
    $wrapperArgs = @(
      '--limit-mib', '8192',
      '--timeout-seconds', $TimeoutSeconds,
      '--report', $report,
      '--'
    )
    $baseEnv = @{
      PATH = $env:PATH
      HOME = $HomeDir
      TMPDIR = $Tmp
      LC_ALL = 'C'
      TZ = 'UTC'
    }
    if ($Kind -eq 'native') {
      $fetchArgs = Get-FetchArgs (Join-Path $Project 'typelisp.pkg') $Mode (-not $Profile)
      $cleanArgs = @(
        $EnvExe, '-i', 'PATH=',
        "HOME=$HomeDir",
        "XDG_CONFIG_HOME=$($Server.Config)",
        "APPDATA=$($Server.Config)",
        "TMPDIR=$Tmp",
        'LC_ALL=C', 'TZ=UTC',
        $NativeExe
      ) + $fetchArgs
      $wrapperArgs += $cleanArgs
      $wrapperEnv = Get-CleanEnv $baseEnv
    } else {
      $wrapperArgs += @($Git) + (Get-CloneArgs $Fixture $Server.Origin $CloneDir)
      $wrapperEnv = Get-GitEnv $true
    }
    $result = Invoke-Child (Join-Path $RepoRoot 'scripts/run-memory-bounded.sh') $wrapperArgs $RepoRoot $wrapperEnv $label $false $wrapperMs
  } else {
    $wrapperArgs = @(
      '-NoProfile',
      '-File', (Join-Path $RepoRoot 'scripts/run-bounded-process.ps1'),
      '-LimitMiB', '8192',
      '-TimeoutSeconds', $TimeoutSeconds,
      '-ReportPath', $report,
      '--'
    )
    if ($Kind -eq 'native') {
      $fetchArgs = Get-FetchArgs (Join-Path $Project 'typelisp.pkg') $Mode (-not $Profile)
      $wrapperArgs += @($NativeExe) + $fetchArgs
      $wrapperEnv = Get-NativeEnv $Server.Config
    } else {
      $wrapperArgs += @($Git) + (Get-CloneArgs $Fixture $Server.Origin $CloneDir)
      $wrapperEnv = Get-GitEnv $true
    }
    $result = Invoke-Child $PwshExe $wrapperArgs $RepoRoot $wrapperEnv $label $false $wrapperMs
  }
  Assert-Exit $result $label
  $props = Read-KeyValueReport $report
  $peak = [int64]0
  if ($props.ContainsKey('peak_memory_bytes')) {
    $peak = [int64]$props['peak_memory_bytes']
  }
  $success = $props['reason'] -eq 'success' -and $props['exit_code'] -eq '0' -and $peak -gt 0
  Check $success "$($Fixture.name) platform $PlatformName report"
  return [pscustomobject]@{
    Bytes = $peak
    Scope = $scope
  }
}

function New-NativeSample([object]$Result, [object]$Terminal, [object]$Cache) {
  return [pscustomobject]@{
    Wall = $Result.WallMs
    Peak = $Result.PeakBytes
    PackReceivedBytes = $Terminal.PackReceivedBytes
    Objects = $Terminal.Objects
    Entries = $Terminal.Entries
    InventoryBytes = $Cache.InventoryBytes
    InventorySha256 = $Cache.InventorySha256
    Digest = $Cache.Digest
    EntryBytes = $Cache.EntryBytes
  }
}

function New-ProfileSample([object]$Result, [object]$MarkerMatch, [object]$Cache) {
  return [pscustomobject]@{
    Wall = $Result.WallMs
    Peak = $Result.PeakBytes
    AllocTotal = [int64]$MarkerMatch.Groups[2].Value
    AllocLive = [int64]$MarkerMatch.Groups[3].Value
    AllocPeak = [int64]$MarkerMatch.Groups[4].Value
    InventoryBytes = $Cache.InventoryBytes
    InventorySha256 = $Cache.InventorySha256
    Digest = $Cache.Digest
  }
}

function New-HostSample(
  [object]$Result,
  [int64]$PackFileBytes,
  [int64]$ObjectCount,
  [int64]$ObjectLogicalBytes,
  [string]$Digest
) {
  return [pscustomobject]@{
    Wall = $Result.WallMs
    Peak = $Result.PeakBytes
    PackFileBytes = $PackFileBytes
    ObjectCount = $ObjectCount
    ObjectLogicalBytes = $ObjectLogicalBytes
    Digest = $Digest
  }
}

function Measure-NativePair {
  param(
    [object]$Fixture,
    [object]$Server,
    [string]$Project,
    [string]$CompilerExe,
    [object]$Samples,
    [string]$FixtureDigest
  )
  $req = Get-RequestCount $Server
  $cold = Invoke-NativeFetch $Fixture $Server $Project 'cold' $CompilerExe $false
  Check ((Get-RequestCount $Server) -gt $req) "$($Fixture.name) cold requests"
  $terminal = Get-NativeTerminal (Read-Events $cold.Stdout) $Fixture 'cold'
  $lockText = [IO.File]::ReadAllText((Join-Path $Project 'typelisp.lock'))
  Check ($lockText.Contains("(commit `"$($Fixture.commit)`")")) "$($Fixture.name) native lock commit"
  $cache = Get-NativeCacheInfo $Project $Fixture
  Check ($cache.Digest -eq $FixtureDigest) "$($Fixture.name) native checkout content"
  $Samples['native-cold'].Add((New-NativeSample $cold $terminal $cache))

  $lockSha = Get-FileSha256 (Join-Path $Project 'typelisp.lock')
  $req = Get-RequestCount $Server
  $warm = Invoke-NativeFetch $Fixture $Server $Project 'hit' $CompilerExe $false
  Check ((Get-RequestCount $Server) -eq $req) "$($Fixture.name) hit requests"
  Check ((Get-FileSha256 (Join-Path $Project 'typelisp.lock')) -eq $lockSha) "$($Fixture.name) hit lock"
  $warmTerminal = Get-NativeTerminal (Read-Events $warm.Stdout) $Fixture 'hit'
  $cache = Get-NativeCacheInfo $Project $Fixture
  Check ($cache.Digest -eq $FixtureDigest -and $cache.InventorySha256 -eq $Fixture.inventory_sha256) "$($Fixture.name) hit cache identity"
  $Samples['native-cache-hit'].Add((New-NativeSample $warm $warmTerminal $cache))
  return [int64]$terminal.PackReceivedBytes
}

function Measure-HostPair {
  param(
    [object]$Fixture,
    [object]$Server,
    [string]$Clone,
    [string]$FixtureDigest,
    [object]$Samples
  )
  $label = "host-$($Fixture.name)"
  $cloneArgs = Get-CloneArgs $Fixture $Server.Origin $Clone
  $hostResult = Invoke-Child $Git $cloneArgs $RepoRoot (Get-GitEnv $true) $label $true $TimeoutMs
  Assert-Exit $hostResult $label
  Check ((Invoke-Git @('-C', $Clone, 'rev-parse', 'HEAD')) -eq $Fixture.commit) "$($Fixture.name) host revision"
  $hostDigest = Get-ContentDigest $Clone @('.git')
  Check ($hostDigest -eq $FixtureDigest) "$($Fixture.name) host checkout content"

  $objectLines = Invoke-Git @(
    '-C', $Clone, 'cat-file', '--batch-all-objects',
    '--batch-check=%(objecttype) %(objectsize)'
  )
  $objectCount = 0
  $objectBytes = [int64]0
  foreach ($line in ($objectLines -split "`n")) {
    $fields = $line.Trim() -split '\s+'
    if ($fields.Count -eq 2 -and $fields[0] -in @('commit', 'tree', 'blob', 'tag')) {
      $objectCount++
      $objectBytes += [int64]$fields[1]
    }
  }
  Check ($objectCount -eq $Fixture.objects -and $objectBytes -eq $Fixture.object_bytes) "$($Fixture.name) host logical objects"

  $packDir = Join-Path $Clone '.git/objects/pack'
  $packs = @(Get-ChildItem -LiteralPath $packDir -Filter '*.pack' -File)
  Check ($packs.Count -ge 1) "$($Fixture.name) host pack exists"
  $packFileBytes = [int64]0
  foreach ($pack in $packs) {
    $packFileBytes += $pack.Length
  }
  Check ($packFileBytes -gt 0) "$($Fixture.name) host pack bytes"
  $Samples['host-git'].Add((New-HostSample $hostResult $packFileBytes $objectCount $objectBytes $hostDigest))
  return [int64]$packFileBytes
}

function Get-AllocationLimitRequest(
  [string]$Text,
  [int64]$ExpectedLimit,
  [string]$Label,
  [int64]$ExpectedRequest = 0
) {
  $found = [regex]::Matches($Text, $AllocationLimitPattern)
  if ($found.Count -eq 0) {
    $tail = $Text.Trim()
    if ($tail.Length -gt 1200) {
      $tail = $tail.Substring($tail.Length - 1200)
    }
    throw "$Label missing allocation-limit evidence at limit ${ExpectedLimit}: $tail"
  }
  [int64]$greatest = 0
  foreach ($match in $found) {
    [int64]$request = 0
    [int64]$reportedLimit = 0
    if (-not [int64]::TryParse($match.Groups[1].Value, [ref]$request) -or
        -not [int64]::TryParse($match.Groups[2].Value, [ref]$reportedLimit)) {
      throw "$Label allocation-limit report overflowed"
    }
    if ($reportedLimit -ne $ExpectedLimit) {
      throw "$Label allocation-limit mismatch: injected $ExpectedLimit, reported $reportedLimit"
    }
    if ($request -le $ExpectedLimit) {
      throw "$Label allocation request $request is not greater than limit $ExpectedLimit"
    }
    if ($request -gt $AllocationProbeCeilingBytes) {
      throw "$Label allocation request $request exceeds ceiling $AllocationProbeCeilingBytes"
    }
    if ($ExpectedRequest -gt 0 -and $request -ne $ExpectedRequest) {
      throw "$Label allocation request $request does not equal observed $ExpectedRequest"
    }
    if ($request -gt $greatest) {
      $greatest = $request
    }
  }
  return $greatest
}

function Get-HostAllocationEvidence(
  [object]$Fixture,
  [object]$Server,
  [string]$FixtureDigest
) {
  [int64]$limit = $AllocationProbeStartLimit
  [int]$attempts = 0
  [bool]$sawLimitFailure = $false
  while ($true) {
    if ($attempts -ge $AllocationProbeMaxAttempts) {
      throw "$($Fixture.name) host allocation probe did not converge within $AllocationProbeMaxAttempts attempts"
    }
    $attempts++
    $clone = Assert-ScratchPath (Join-Path $Scratch "c/alloc-$($Fixture.name)-$attempts")
    $envMap = Get-GitEnv $true
    $envMap['GIT_ALLOC_LIMIT'] = [string]$limit
    $label = "host-alloc-$($Fixture.name)-$limit"
    $result = Invoke-Child $Git (Get-CloneArgs $Fixture $Server.Origin $clone) $RepoRoot $envMap $label $false $TimeoutMs
    $found = [regex]::Matches($result.Stderr, $AllocationLimitPattern)
    if ($result.ExitCode -eq 0) {
      if ($found.Count -ne 0) {
        throw "$($Fixture.name) host allocation probe exited zero with allocation error at limit $limit"
      }
      if (-not $sawLimitFailure) {
        throw "$($Fixture.name) host allocation probe had no starting allocation-limit failure at limit $limit"
      }
      Check ((Invoke-Git @('-C', $clone, 'rev-parse', 'HEAD')) -eq $Fixture.commit) "$($Fixture.name) host allocation probe revision"
      Check ((Get-ContentDigest $clone @('.git')) -eq $FixtureDigest) "$($Fixture.name) host allocation probe content"
      [int64]$observed = $limit
      if ($attempts -ge $AllocationProbeMaxAttempts) {
        throw "$($Fixture.name) host allocation probe exceeded $AllocationProbeMaxAttempts attempts before tight check"
      }
      $attempts++
      [int64]$tightLimit = $observed - 1
      $tightClone = Assert-ScratchPath (Join-Path $Scratch "c/alloc-$($Fixture.name)-$attempts")
      $tightEnv = Get-GitEnv $true
      $tightEnv['GIT_ALLOC_LIMIT'] = [string]$tightLimit
      $tightLabel = "host-alloc-$($Fixture.name)-$tightLimit"
      $tight = Invoke-Child $Git (Get-CloneArgs $Fixture $Server.Origin $tightClone) $RepoRoot $tightEnv $tightLabel $false $TimeoutMs
      if ($tight.ExitCode -eq 0) {
        throw "$($Fixture.name) host allocation probe tight limit $tightLimit unexpectedly succeeded"
      }
      $null = Get-AllocationLimitRequest $tight.Stderr $tightLimit "$($Fixture.name) host allocation probe tight check" $observed
      return [pscustomobject]@{
        LargestRequestBytes = $observed
        GitVersion = $script:HostGitVersion
      }
    }
    if ($found.Count -eq 0) {
      $tail = ($result.Stderr + "`n" + $result.Stdout).Trim()
      if ($tail.Length -gt 1200) {
        $tail = $tail.Substring($tail.Length - 1200)
      }
      throw "$($Fixture.name) host allocation probe unrelated failure at limit ${limit}: $tail"
    }
    $limit = Get-AllocationLimitRequest $result.Stderr $limit "$($Fixture.name) host allocation probe"
    $sawLimitFailure = $true
  }
}

function Measure-AllocationPair {
  param(
    [object]$Fixture,
    [object]$Server,
    [string]$Project,
    [string]$ProbeExe,
    [string]$FixtureDigest,
    [object]$Samples
  )
  $cold = Invoke-NativeFetch $Fixture $Server $Project 'cold' $ProbeExe $true
  $coldMatch = [regex]::Match($cold.Stderr, $AllocationPattern)
  Check ($coldMatch.Success -and $coldMatch.Groups[1].Value -eq '0') "$($Fixture.name) allocation cold status"
  $cache = Get-NativeCacheInfo $Project $Fixture
  Check ($cache.Digest -eq $FixtureDigest) "$($Fixture.name) allocation cold content"
  $Samples['native-profile-cold'].Add((New-ProfileSample $cold $coldMatch $cache))

  $req = Get-RequestCount $Server
  $warm = Invoke-NativeFetch $Fixture $Server $Project 'hit' $ProbeExe $true
  Check ((Get-RequestCount $Server) -eq $req) "$($Fixture.name) allocation hit requests"
  $warmMatch = [regex]::Match($warm.Stderr, $AllocationPattern)
  Check ($warmMatch.Success -and $warmMatch.Groups[1].Value -eq '0') "$($Fixture.name) allocation hit status"
  $cache = Get-NativeCacheInfo $Project $Fixture
  Check ($cache.Digest -eq $FixtureDigest -and $cache.InventorySha256 -eq $Fixture.inventory_sha256) "$($Fixture.name) allocation hit identity"
  $Samples['native-profile-cache-hit'].Add((New-ProfileSample $warm $warmMatch $cache))
}

$TypeDefs = @(
  @{
    Key = 'native-cold'
    Arm = 'native'
    Mode = 'native-cold'
    Kind = 'native'
  },
  @{
    Key = 'native-cache-hit'
    Arm = 'native'
    Mode = 'native-cache-hit'
    Kind = 'native'
  },
  @{
    Key = 'host-git'
    Arm = 'host-git'
    Mode = 'clone'
    Kind = 'host'
  },
  @{
    Key = 'native-profile-cold'
    Arm = 'native-profile'
    Mode = 'native-cold'
    Kind = 'profile'
  },
  @{
    Key = 'native-profile-cache-hit'
    Arm = 'native-profile'
    Mode = 'native-cache-hit'
    Kind = 'profile'
  }
)

$RequiredDefs = @($TypeDefs | Where-Object { -not ($SkipHostReference -and $_.Key -eq 'host-git') })

function New-SampleSet {
  $set = @{}
  foreach ($definition in $TypeDefs) {
    $set[$definition.Key] = [Collections.Generic.List[object]]::new()
  }
  return $set
}

function Get-UnreadPeakArms([hashtable]$Samples) {
  return @($RequiredDefs | ForEach-Object { $_.Key } | Where-Object {
    @($Samples[$_] | Where-Object { $null -eq $_.Peak -or $_.Peak -le 0 }).Count -gt 0
  })
}

# Proves on this host that the peak of a child that exits at once is read in
# full, and that one failed read marks its arm unread.
function Test-PeakRead([string]$TouchExe) {
  $peaks = @()
  foreach ($arguments in @(@(), @('touch'))) {
    $result = Invoke-Child $TouchExe $arguments $RepoRoot (Get-NativeEnv $HomeDir) 'peak-read control' $true
    Assert-Exit $result 'peak-read control'
    $peaks += $result.PeakBytes
  }
  Check ($null -ne $peaks[0] -and $peaks[0] -lt $PeakControlFloor / 2) "idle peak-read control reported '$($peaks[0])' bytes"
  Check ($null -ne $peaks[1] -and $peaks[1] -ge $PeakControlFloor) "peak-read control touched $PeakControlBytes bytes and reported '$($peaks[1])'"

  $failed = Read-ExitedPeak ([IntPtr]::Zero) (Join-Path $Scratch 'plat/absent')
  Check ($null -eq $failed.Bytes -and $failed.Error -match 'GetProcessMemoryInfo failed|report missing') "failed-read control: '$($failed.Bytes)' '$($failed.Error)'"
  $samples = New-SampleSet
  foreach ($definition in $RequiredDefs) {
    foreach ($peak in @($peaks[1], $failed.Bytes)) {
      $samples[$definition.Key].Add([pscustomobject]@{ Peak = $peak })
    }
  }
  Check (@(Get-UnreadPeakArms $samples).Count -eq $RequiredDefs.Count) 'failed-read control arms'
  return [ordered]@{ touched_bytes = $PeakControlBytes; idle_peak_bytes = $peaks[0]; touched_peak_bytes = $peaks[1] }
}

function Write-Measurement(
  [object]$Fixture,
  [hashtable]$Definition,
  [object[]]$Samples,
  [object]$Platform,
  [object]$HostAllocation
) {
  Check ($Samples.Count -eq $Repeats) "$($Fixture.name) $($Definition.Key) samples"
  foreach ($sample in $Samples) {
    Check ($null -ne $sample.Wall -and $sample.Wall -ge 0) "$($Fixture.name) $($Definition.Key) wall time"
  }
  Check ($null -ne $Platform -and $Platform.Bytes -gt 0) "$($Fixture.name) $($Definition.Key) platform peak"

  $peakScope = if ($IsWindows) {
    'windows_direct_child_peak_working_set_read_after_exit'
  } else {
    'gnu_time_wait4_max_rss_including_largest_reaped_child'
  }
  $wallValues = @($Samples | ForEach-Object { $_.Wall })

  $row = [ordered]@{
    schema = 1
    record = 'git-checkout-measure'
    fixture = $Fixture.name
    fixture_id = "$($Fixture.name)-$($Fixture.format)-seed20261221-$($Fixture.commit.Substring(0, 12))"
    object_format = $Fixture.format
    commit = $Fixture.commit
    arm = $Definition.Arm
    mode = $Definition.Mode
    samples = $Samples.Count
    wall_ms_median = Get-Median $wallValues 3
    peak_memory_bytes_median = Get-Median @($Samples | ForEach-Object { $_.Peak }) 0
    peak_memory_scope = $peakScope
    pack_received_bytes_median = $null
    pack_file_bytes_median = $null
    object_count = $null
    object_logical_bytes = $null
    entries = $null
    inventory_bytes = $null
    inventory_sha256 = $null
    checkout_content_sha256 = $null
    cache_entry_bytes_median = $null
    allocation_total_bytes_median = $null
    allocation_live_delta_bytes_median = $null
    allocation_peak_live_bytes_median = $null
    allocation_largest_observed_request_bytes = $null
    allocation_scope = $null
    host_git_version = $null
    platform_peak_memory_bytes = [int64]$Platform.Bytes
    platform_peak_memory_scope = $Platform.Scope
  }

  if ($Definition.Kind -eq 'native') {
    $row.pack_received_bytes_median = Get-Median @($Samples | ForEach-Object { $_.PackReceivedBytes }) 0
    $row.object_count = [int64]$Samples[0].Objects
    $row.object_logical_bytes = [int64]$Fixture.object_bytes
    $row.entries = [int64]$Samples[0].Entries
    $row.inventory_bytes = [int64]$Samples[0].InventoryBytes
    $row.inventory_sha256 = $Samples[0].InventorySha256
    $row.checkout_content_sha256 = $Samples[0].Digest
    $row.cache_entry_bytes_median = Get-Median @($Samples | ForEach-Object { $_.EntryBytes }) 0
  } elseif ($Definition.Kind -eq 'host') {
    Check ($null -ne $HostAllocation) "$($Fixture.name) host allocation evidence"
    $row.allocation_largest_observed_request_bytes = [int64]$HostAllocation.LargestRequestBytes
    $row.allocation_scope = 'host_git_client_wrapper_guarded_single_request_limit_test_evidence_not_total_or_peak_live'
    $row.host_git_version = $HostAllocation.GitVersion
    $row.pack_file_bytes_median = Get-Median @($Samples | ForEach-Object { $_.PackFileBytes }) 0
    $row.object_count = [int64]$Samples[0].ObjectCount
    $row.object_logical_bytes = [int64]$Samples[0].ObjectLogicalBytes
    $row.checkout_content_sha256 = $Samples[0].Digest
  } else {
    foreach ($sample in $Samples) {
      Check ($sample.AllocTotal -gt 0 -and $sample.AllocPeak -gt 0) "$($Fixture.name) $($Definition.Key) allocation"
    }
    $row.allocation_total_bytes_median = Get-Median @($Samples | ForEach-Object { $_.AllocTotal }) 0
    $row.allocation_live_delta_bytes_median = Get-Median @($Samples | ForEach-Object { $_.AllocLive }) 0
    $row.allocation_peak_live_bytes_median = Get-Median @($Samples | ForEach-Object { $_.AllocPeak }) 0
    $row.allocation_scope = 'runtime_profile_fetch_alloc'
    $row.inventory_bytes = [int64]$Samples[0].InventoryBytes
    $row.inventory_sha256 = $Samples[0].InventorySha256
    $row.checkout_content_sha256 = $Samples[0].Digest
  }
  return $row
}

$runError = $null
$incomplete = $null
$cleanupErrors = [Collections.Generic.List[string]]::new()
try {
  $Git = Resolve-RealGit $Git
  $script:HostGitVersion = Invoke-Git @('--version')
  Check ($script:HostGitVersion -match '^git version ') 'host git version'
  $prepared = @($Fixtures | ForEach-Object { New-Fixture $_ })
  $buildEnv = Get-CleanEnv @{
    PATH = $env:PATH
    HOME = $HomeDir
    TMPDIR = $Tmp
    LC_ALL = 'C'
    TZ = 'UTC'
  }

  $refsExe = Join-Path $Scratch "bin/refs$Exe"
  $build = Invoke-Child $Compiler @(
    'build', (Join-Path $RepoRoot 'tests/fixtures/git_refs_server.tl'),
    '--opt-level', '0', '-o', $refsExe
  ) $RepoRoot $buildEnv 'fixture server build' $false $TimeoutMs
  Assert-Exit $build 'fixture server build'
  Check (Test-Path -LiteralPath $refsExe -PathType Leaf) 'fixture server executable'

  $probeExe = Join-Path $Scratch "bin/alloc$Exe"
  $build = Invoke-Child $Compiler @(
    'build', (Join-Path $RepoRoot 'tools/git-checkout-alloc-probe/main.tl'),
    '--stdlib-root', (Join-Path $RepoRoot 'src'),
    '--stdlib-root', (Join-Path $RepoRoot 'stdlib'),
    '--opt-level', '2', '-o', $probeExe
  ) $RepoRoot $buildEnv 'allocation probe build' $false $TimeoutMs
  Assert-Exit $build 'allocation probe build'
  Check (Test-Path -LiteralPath $probeExe -PathType Leaf) 'allocation probe executable'

  $touchExe = Join-Path $Scratch "bin/touch$Exe"
  $build = Invoke-Child $Compiler @(
    'build', (Join-Path $RepoRoot 'tools/git-checkout-alloc-probe/touch.tl'),
    '--opt-level', '0', '-o', $touchExe
  ) $RepoRoot $buildEnv 'peak-read control build' $false $TimeoutMs
  Assert-Exit $build 'peak-read control build'
  $peakControl = Test-PeakRead $touchExe

  $server = Start-FixtureServer

  foreach ($item in $prepared) {
    $fixture = $item.Fx
    $fixtureDigest = $item.Digest
    $samples = New-SampleSet

    for ($iteration = 1; $iteration -le $Repeats; $iteration++) {
      $project = New-NativeProject (Join-Path $Scratch "p/nc-$($fixture.name)-$iteration") $fixture.name
      $clone = Assert-ScratchPath (Join-Path $Scratch "c/host-$($fixture.name)-$iteration")

      $nativePack = $null
      $hostPack = $null
      if ($iteration % 2 -eq 1) {
        $nativePack = Measure-NativePair $fixture $server $project $Compiler $samples $fixtureDigest
        if (-not $SkipHostReference) {
          $hostPack = Measure-HostPair $fixture $server $clone $fixtureDigest $samples
        }
      } else {
        if (-not $SkipHostReference) {
          $hostPack = Measure-HostPair $fixture $server $clone $fixtureDigest $samples
        }
        $nativePack = Measure-NativePair $fixture $server $project $Compiler $samples $fixtureDigest
      }
      if (-not $SkipHostReference) {
        Check ($nativePack -eq $hostPack) "$($fixture.name) pair $iteration host pack file bytes $hostPack != native cold received bytes $nativePack"
      }

      $allocProject = New-NativeProject (Join-Path $Scratch "p/na-$($fixture.name)-$iteration") $fixture.name
      Measure-AllocationPair $fixture $server $allocProject $probeExe $fixtureDigest $samples
    }

    $missing = @(Get-UnreadPeakArms $samples)
    if ($missing.Count -gt 0) {
      $incomplete = [ordered]@{
        schema = 1
        record = 'git-checkout-verify'
        status = 'incomplete'
        reason = 'peak_memory_read_failed'
        fixture = $fixture.name
        arms = $missing
      }
      break
    }

    $platform = @{}
    $planProject = New-NativeProject (Join-Path $Scratch "p/plat-native-$($fixture.name)") $fixture.name
    $platform['native-cold'] = Get-PlatformRef $fixture $server 'native' 'cold' $planProject '' $Compiler $false 'native-cold'
    $platform['native-cache-hit'] = Get-PlatformRef $fixture $server 'native' 'hit' $planProject '' $Compiler $false 'native-cache-hit'

    $profileProject = New-NativeProject (Join-Path $Scratch "p/plat-profile-$($fixture.name)") $fixture.name
    $platform['native-profile-cold'] = Get-PlatformRef $fixture $server 'native' 'cold' $profileProject '' $probeExe $true 'native-profile-cold'
    $platform['native-profile-cache-hit'] = Get-PlatformRef $fixture $server 'native' 'hit' $profileProject '' $probeExe $true 'native-profile-cache-hit'

    $hostAllocation = $null
    if (-not $SkipHostReference) {
      $platformClone = Assert-ScratchPath (Join-Path $Scratch "c/plat-$($fixture.name)")
      $platform['host-git'] = Get-PlatformRef $fixture $server 'host' 'cold' '' $platformClone '' $false 'host-git'
      Check ((Get-ContentDigest $platformClone @('.git')) -eq $fixtureDigest) "$($fixture.name) platform host content"
      $hostAllocation = Get-HostAllocationEvidence $fixture $server $fixtureDigest
    }

    foreach ($definition in $RequiredDefs) {
      $platformRef = $platform[$definition.Key]
      $row = Write-Measurement $fixture $definition $samples[$definition.Key].ToArray() $platformRef $hostAllocation
      Write-Output ($row | ConvertTo-Json -Compress -Depth 4)
    }
  }

  if ($null -ne $incomplete) {
    Write-Output ($incomplete | ConvertTo-Json -Compress -Depth 4)
  } else {
    $verify = [ordered]@{
      schema = 1
      record = 'git-checkout-verify'
      status = 'pass'
      checks = $script:Checks
      compiler_sha256 = Get-FileSha256 $Compiler
      host_git_version = $script:HostGitVersion
      host_git_path = $Git
      peak_read_control = $peakControl
      host_reference = (-not $SkipHostReference)
      fixtures = @($Fixtures | ForEach-Object { $_.name })
      inventory_sha256 = @{}
      checkout_content_sha256 = @{}
    }
    foreach ($item in $prepared) {
      $verify.inventory_sha256[$item.Fx.name] = $item.Fx.inventory_sha256
      $verify.checkout_content_sha256[$item.Fx.name] = $item.Digest
    }
    Write-Output ($verify | ConvertTo-Json -Compress -Depth 6)
  }
} catch {
  $runError = $_
} finally {
  Stop-FixtureServer $cleanupErrors
  if (Test-Path -LiteralPath $Scratch) {
    try {
      Remove-Item -LiteralPath $Scratch -Recurse -Force -ErrorAction Stop
    } catch {
      $cleanupErrors.Add("scratch remove: $($_.Exception.Message)")
    }
  }
  if (Test-Path -LiteralPath $Scratch) {
    $cleanupErrors.Add("scratch remains: $Scratch")
  }
  $parent = Split-Path -Parent $Scratch
  if ((Test-Path -LiteralPath $parent) -and -not (Get-ChildItem -LiteralPath $parent -Force)) {
    try {
      Remove-Item -LiteralPath $parent -Force -ErrorAction Stop
    } catch {
      $cleanupErrors.Add("scratch parent remove: $($_.Exception.Message)")
    }
  }
}

if ($cleanupErrors.Count -gt 0 -or $null -ne $runError) {
  $parts = @()
  if ($runError) {
    $parts += "measurement failed: $($runError.Exception.Message)"
  }
  if ($cleanupErrors.Count -gt 0) {
    $parts += "cleanup failed: $($cleanupErrors -join '; ')"
  }
  throw ($parts -join ' | ')
}
if ($null -ne $incomplete) {
  [Console]::Error.WriteLine("measurement incomplete: $($incomplete.fixture) has an unread peak for $($incomplete.arms -join ', ')")
  exit 2
}
