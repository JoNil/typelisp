# ci-windows-2-heartbeat.ps1 - TEMPORARY diagnostic for CI lane windows-2.
#
# REMOVE this file and its two steps in .github/workflows/ci.yml once the cause
# of the lost windows-2 runners is fixed, or on 5 January 2027 at the latest.
#
# About 5% of windows-2 lanes die with "The hosted runner lost communication
# with the server", and their log dies with them. This process samples the
# machine beside the gates and publishes the samples to a check run, which
# survives the runner.
#
# - It never decides anything: the check run is created completed/neutral, so a
#   dead runner leaves no pending check. Every error is swallowed.
# - `start` launches `run` through ShellExecute from a step of its own. `run`
#   therefore belongs to no gate, no gate's Job Object and no gate's console,
#   and inherits no handle the step would wait for.
# - It publishes machine counters and the names of processes, gates and event
#   sources. It never publishes command lines, event messages, environment
#   variables or tokens.
# - GITHUB_TOKEN allows 1000 requests an hour for the whole repository. A lane
#   sends at most 31, one a minute plus the last, and pauses while fewer than
#   $RateFloor remain. A token that may not write checks ends the process.
#
# Usage: pwsh -File scripts/ci-windows-2-heartbeat.ps1 -Mode start
#   GH_TOKEN, HEAD_SHA and the runner's GITHUB_*/RUNNER_TEMP must be set.
#   Creating $RUNNER_TEMP/ci-heartbeat/stop ends the process.

param(
    [ValidateSet('start', 'run')] [string]$Mode = 'run',
    [double]$SampleSeconds = 20,
    [double]$PublishSeconds = 60,
    [double]$MaxMinutes = 30
)

$ErrorActionPreference = 'Stop'
$CheckName = 'windows-2 heartbeat (diagnostic)'
$MaxRequests = 31
$RateFloor = 400
$MaxTextChars = 60000
$StateDir = Join-Path $env:RUNNER_TEMP 'ci-heartbeat'

if ($Mode -eq 'start') {
    try {
        [IO.Directory]::CreateDirectory($StateDir) | Out-Null
        Remove-Item -LiteralPath (Join-Path $StateDir 'stop') -ErrorAction SilentlyContinue
        $quoted = '"' + $PSCommandPath + '"'
        Start-Process -FilePath (Get-Process -Id $PID).Path -WindowStyle Hidden `
            -WorkingDirectory $env:RUNNER_TEMP `
            -ArgumentList "-NoProfile -NonInteractive -ExecutionPolicy Bypass -File $quoted -Mode run"
    } catch {
        Write-Output ('heartbeat not started: ' + $_.Exception.GetType().Name)
    }
    exit 0
}

$token = $env:GH_TOKEN
Remove-Item Env:GH_TOKEN -ErrorAction SilentlyContinue
$clock = [Diagnostics.Stopwatch]::StartNew()
$self = [Diagnostics.Process]::GetCurrentProcess()

# A failed reading is shown as `-`; it never stops the sampling.
function Read-Metric([scriptblock]$Body) {
    try { & $Body } catch { '-' }
}

function Write-Status([string]$Text) {
    try { [IO.File]::WriteAllText((Join-Path $StateDir 'status.txt'), $Text + "`n") } catch { }
}

Read-Metric { $self.PriorityClass = [Diagnostics.ProcessPriorityClass]::BelowNormal } | Out-Null

Read-Metric {
    Add-Type -TypeDefinition @'
using System;
using System.Runtime.InteropServices;

public static class HeartbeatNative
{
    [StructLayout(LayoutKind.Sequential)]
    struct PerformanceInformation
    {
        public uint Size;
        public UIntPtr CommitTotal, CommitLimit, CommitPeak, PhysicalTotal, PhysicalAvailable,
            SystemCache, KernelTotal, KernelPaged, KernelNonpaged, PageSize;
        public uint HandleCount, ProcessCount, ThreadCount;
    }

    [StructLayout(LayoutKind.Sequential)]
    struct PageFileInformation
    {
        public uint Size, Reserved;
        public UIntPtr Total, InUse, Peak;
    }

    delegate bool PageFileCallback(IntPtr context, ref PageFileInformation info, IntPtr name);

    [DllImport("kernel32.dll", EntryPoint = "K32GetPerformanceInfo", SetLastError = true)]
    static extern bool GetPerformanceInfo(ref PerformanceInformation info, uint size);

    [DllImport("kernel32.dll", EntryPoint = "K32EnumPageFilesW", SetLastError = true)]
    static extern bool EnumPageFiles(PageFileCallback callback, IntPtr context);

    [DllImport("kernel32.dll", SetLastError = true)]
    static extern bool GetSystemTimes(out long idle, out long kernel, out long user);

    static void Check(bool ok)
    {
        if (!ok) throw new System.ComponentModel.Win32Exception(Marshal.GetLastWin32Error());
    }

    static PerformanceInformation Performance()
    {
        var info = new PerformanceInformation();
        info.Size = (uint)Marshal.SizeOf(typeof(PerformanceInformation));
        Check(GetPerformanceInfo(ref info, info.Size));
        return info;
    }

    // MiB: commit, commit limit, commit peak, RAM, available RAM, nonpaged and
    // paged pool. Then handles, processes, threads.
    public static long[] Memory()
    {
        var i = Performance();
        ulong page = i.PageSize.ToUInt64();
        Func<UIntPtr, long> mib = pages => (long)(pages.ToUInt64() * page / 1048576);
        return new long[] {
            mib(i.CommitTotal), mib(i.CommitLimit), mib(i.CommitPeak), mib(i.PhysicalTotal),
            mib(i.PhysicalAvailable), mib(i.KernelNonpaged), mib(i.KernelPaged),
            i.HandleCount, i.ProcessCount, i.ThreadCount };
    }

    // MiB in use and in total over all page files.
    public static long[] PageFiles()
    {
        ulong used = 0, total = 0, page = Performance().PageSize.ToUInt64();
        PageFileCallback add = delegate(IntPtr context, ref PageFileInformation info, IntPtr name) {
            used += info.InUse.ToUInt64();
            total += info.Total.ToUInt64();
            return true;
        };
        Check(EnumPageFiles(add, IntPtr.Zero));
        GC.KeepAlive(add);
        return new long[] { (long)(used * page / 1048576), (long)(total * page / 1048576) };
    }

    // Idle and total CPU time of all processors (kernel time includes idle).
    public static long[] CpuTimes()
    {
        long idle, kernel, user;
        Check(GetSystemTimes(out idle, out kernel, out user));
        return new long[] { idle, kernel + user };
    }
}
'@
} | Out-Null

# The newest record of an event log, so only later events are reported.
function Get-LastEventId([string]$Log) {
    $query = [Diagnostics.Eventing.Reader.EventLogQuery]::new($Log, 'LogName', '*')
    $query.ReverseDirection = $true
    $reader = [Diagnostics.Eventing.Reader.EventLogReader]::new($query)
    try {
        $record = $reader.ReadEvent()
        if ($null -eq $record) { 0L } else { [long]$record.RecordId; $record.Dispose() }
    } finally { $reader.Dispose() }
}

$eventLogs = [ordered]@{}
foreach ($log in 'System', 'Microsoft-Windows-Windows Defender/Operational') {
    $last = Read-Metric { Get-LastEventId $log }
    if ($last -isnot [string]) { $eventLogs[$log] = $last }
}

# `source:id*count` of every event since the previous sample, without messages.
function Get-NewEvents {
    $seen = [ordered]@{}
    foreach ($log in @($eventLogs.Keys)) {
        $filter = '*[System[EventRecordID>' + $eventLogs[$log] + ']]'
        $query = [Diagnostics.Eventing.Reader.EventLogQuery]::new($log, 'LogName', $filter)
        $reader = [Diagnostics.Eventing.Reader.EventLogReader]::new($query)
        try {
            for ($n = 0; $n -lt 50; $n++) {
                $record = $reader.ReadEvent()
                if ($null -eq $record) { break }
                $key = ($record.ProviderName -replace '^Microsoft-Windows-', '') + ':' + $record.Id
                $seen[$key] = 1 + [int]$seen[$key]
                $eventLogs[$log] = [long]$record.RecordId
                $record.Dispose()
            }
        } finally { $reader.Dispose() }
    }
    if ($seen.Count -eq 0) { return '-' }
    ($seen.Keys | ForEach-Object { $_ + '*' + $seen[$_] }) -join ','
}

$queueCounter = Read-Metric {
    [Diagnostics.PerformanceCounter]::new('System', 'Processor Queue Length', $true)
}
$poolRunning = Join-Path $env:GITHUB_WORKSPACE 'target/ci-verify-pool/running'
$script:cpuBefore = Read-Metric { , [HeartbeatNative]::CpuTimes() }

function Get-FreeMiB([string]$Drive) {
    [long]([IO.DriveInfo]::new($Drive).AvailableFreeSpace / 1MB)
}

$columns = 'utc', 'late_ms', 'commit_mib', 'commit_limit_mib', 'commit_peak_mib', 'ram_free_mib',
    'pagefile_used/total_mib', 'pool_nonpaged/paged_mib', 'cpu_pct', 'cpu_queue', 'c_free_mib', 'd_free_mib',
    'processes', 'threads', 'handles', 'top_commit_mib', 'gates', 'new_events'

function Get-Sample([long]$LateMs) {
    $m = Read-Metric { , [HeartbeatNative]::Memory() }
    if ($m -is [string]) { $m = @('-') * 10 }
    $script:ramTotal = $m[3]
    $cpu = Read-Metric {
        $now = [HeartbeatNative]::CpuTimes()
        $total = $now[1] - $script:cpuBefore[1]
        $idle = $now[0] - $script:cpuBefore[0]
        $script:cpuBefore = $now
        if ($total -gt 0) { [int](100 * ($total - $idle) / $total) } else { '-' }
    }
    # A process may set its name to its command line: keep the leading word.
    $top = Read-Metric {
        $all = [Diagnostics.Process]::GetProcesses()
        try {
            $rows = foreach ($p in $all) {
                try { [pscustomobject]@{ Name = $p.ProcessName; MiB = [long]($p.PagedMemorySize64 / 1MB) } } catch { }
            }
            ($rows | Sort-Object MiB -Descending | Select-Object -First 5 |
                ForEach-Object { [regex]::Match($_.Name, '^[\w.-]{0,32}').Value + ':' + $_.MiB }) -join ','
        } finally { foreach ($p in $all) { $p.Dispose() } }
    }
    $gates = Read-Metric {
        $names = @([IO.Directory]::GetFiles($poolRunning) | ForEach-Object { [IO.Path]::GetFileName($_) })
        if ($names.Count) { $names -join ',' } else { '-' }
    }
    (@(
        [DateTime]::UtcNow.ToString('HH:mm:ss'), $LateMs, $m[0], $m[1], $m[2], $m[4],
        (Read-Metric { [HeartbeatNative]::PageFiles() -join '/' }), "$($m[5])/$($m[6])",
        $cpu, (Read-Metric { [int]$queueCounter.NextValue() }),
        (Read-Metric { Get-FreeMiB 'C' }), (Read-Metric { Get-FreeMiB 'D' }),
        $m[8], $m[9], $m[7], $top, $gates, (Read-Metric { Get-NewEvents })
    ) -join "`t")
}

$client = [Net.Http.HttpClient]::new()
$client.Timeout = [TimeSpan]::FromSeconds(20)
$client.DefaultRequestHeaders.Add('Authorization', "Bearer $token")
$client.DefaultRequestHeaders.Add('Accept', 'application/vnd.github+json')
$client.DefaultRequestHeaders.Add('User-Agent', 'ci-heartbeat')
$checksUrl = "$env:GITHUB_API_URL/repos/$env:GITHUB_REPOSITORY/check-runs"
$rows = [Collections.Generic.List[string]]::new()
$script:checkId = $null
$script:request = $null
$script:requests = 0
$script:failures = 0
$script:pausedUntil = 0L
$script:denied = $false
$bootMinutes = [int]([Environment]::TickCount64 / 60000)

function Get-Cost {
    $self.Refresh()
    '{0:0.0} CPU s in {1:0.0} min, {2} MiB commit, {3} requests, {4} failed' -f `
        $self.TotalProcessorTime.TotalSeconds, $clock.Elapsed.TotalMinutes,
        [int]($self.PagedMemorySize64 / 1MB), $script:requests, $script:failures
}

# Send the samples without waiting, so a slow request cannot delay a sample.
function Send-Samples([string]$State) {
    if ($script:denied -or $null -ne $script:request -or $script:requests -ge $MaxRequests) { return }
    if ([DateTimeOffset]::UtcNow.ToUnixTimeSeconds() -lt $script:pausedUntil) { return }
    $header = $columns -join "`t"
    $size = $header.Length
    $first = $rows.Count
    while ($first -gt 0 -and $size + $rows[$first - 1].Length + 1 -lt $MaxTextChars) {
        $first--
        $size += $rows[$first].Length + 1
    }
    $kept = $rows.GetRange($first, $rows.Count - $first)
    $output = @{
        title = "$State, $($rows.Count) samples, last $([DateTime]::UtcNow.ToString('HH:mm:ss')) UTC"
        summary = (@(
            'Temporary diagnostic for lost windows-2 runners. It never affects the lane.'
            ''
            "- run: $env:GITHUB_RUN_ID attempt $env:GITHUB_RUN_ATTEMPT"
            "- image: $env:ImageOS $env:ImageVersion, $([Environment]::ProcessorCount) CPUs, $script:ramTotal MiB RAM"
            "- machine age at start: $bootMinutes min"
            "- heartbeat cost: $(Get-Cost)"
        ) -join "`n")
        text = "``````text`n$header`n$($kept -join "`n")`n``````"
    }
    $body = @{ output = $output }
    $method = [Net.Http.HttpMethod]::Patch
    $url = "$checksUrl/$script:checkId"
    if ($null -eq $script:checkId) {
        $method = [Net.Http.HttpMethod]::Post
        $url = $checksUrl
        $body.name = $CheckName
        $body.head_sha = $env:HEAD_SHA
        $body.status = 'completed'
        $body.conclusion = 'neutral'
        $body.external_id = "$env:GITHUB_RUN_ID-$env:GITHUB_RUN_ATTEMPT"
        $body.details_url = "$env:GITHUB_SERVER_URL/$env:GITHUB_REPOSITORY/actions/runs/$env:GITHUB_RUN_ID/attempts/$env:GITHUB_RUN_ATTEMPT"
    }
    $message = [Net.Http.HttpRequestMessage]::new($method, $url)
    $message.Content = [Net.Http.StringContent]::new(
        ($body | ConvertTo-Json -Compress), [Text.Encoding]::UTF8, 'application/json')
    $script:requests++
    $script:request = $client.SendAsync($message)
}

function Complete-Request {
    if ($null -eq $script:request -or -not $script:request.IsCompleted) { return }
    $task = $script:request
    $script:request = $null
    try {
        $response = $task.GetAwaiter().GetResult()
        $remaining = $null
        $reset = $null
        $values = $null
        if ($response.Headers.TryGetValues('x-ratelimit-remaining', [ref]$values)) { $remaining = [int]@($values)[0] }
        if ($response.Headers.TryGetValues('x-ratelimit-reset', [ref]$values)) { $reset = [long]@($values)[0] }
        if ($null -ne $remaining -and $null -ne $reset -and $remaining -lt $RateFloor) {
            $script:pausedUntil = $reset
        }
        if ($response.IsSuccessStatusCode) {
            if ($null -eq $script:checkId) {
                $script:checkId = ($response.Content.ReadAsStringAsync().GetAwaiter().GetResult() | ConvertFrom-Json).id
            }
        } else {
            $script:failures++
            # A read-only token never becomes writable. An exhausted limit does:
            # the primary one reports 0 remaining, a secondary one Retry-After.
            $code = [int]$response.StatusCode
            if ($null -ne $response.Headers.RetryAfter) {
                $script:pausedUntil = [DateTimeOffset]::UtcNow.ToUnixTimeSeconds() + 300
            } elseif ($code -in 401, 403, 404 -and $remaining -ne 0) { $script:denied = $true }
        }
        $response.Dispose()
    } catch { $script:failures++ }
}

try {
    $clock.Restart()
    $due = 0.0
    $lastPublish = - $PublishSeconds
    $stopFile = Join-Path $StateDir 'stop'
    $state = 'sampling'
    while ($state -eq 'sampling') {
        if (Test-Path -LiteralPath $stopFile) { $state = 'verification ended' }
        elseif ($clock.Elapsed.TotalMinutes -ge $MaxMinutes) { $state = 'sampling limit reached' }
        $now = $clock.Elapsed.TotalSeconds
        if ($state -ne 'sampling' -or $now -ge $due) {
            $late = if ($now -ge $due) { [long](1000 * ($now - $due)) } else { 0 }
            $rows.Add((Get-Sample $late))
            # A sample more than one period late replaces those it missed.
            while ($due -le $now) { $due += $SampleSeconds }
            Write-Status ("$state; $(Get-Cost)`n" + ($columns -join "`t") + "`n" + $rows[$rows.Count - 1])
        }
        Complete-Request
        if ($script:denied) { break }
        # The last of $MaxRequests is kept for the closing state.
        if ($state -eq 'sampling' -and $now - $lastPublish -ge $PublishSeconds -and $script:requests -lt $MaxRequests - 1) {
            $lastPublish = $now
            Send-Samples $state
        }
        if ($state -eq 'sampling') {
            $wait = 1000 * ($due - $clock.Elapsed.TotalSeconds)
            Start-Sleep -Milliseconds ([int][Math]::Max(10, [Math]::Min(1000, $wait)))
        }
    }
    if ($state -ne 'sampling') {
        if ($null -ne $script:request) { try { $script:request.Wait(20000) | Out-Null } catch { } }
        Complete-Request
        Send-Samples $state
        if ($null -ne $script:request) { try { $script:request.Wait(20000) | Out-Null } catch { } }
        Complete-Request
        Write-Status "$state; $(Get-Cost)"
    }
} catch {
    Write-Status ('stopped by ' + $_.Exception.GetType().Name)
}
exit 0
