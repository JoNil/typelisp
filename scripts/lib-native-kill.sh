#!/usr/bin/env sh
# Source it (not exec): `. "$ROOT/scripts/lib-native-kill.sh"`. POSIX sh only.
# Codegen case rows have native_kill without sourcing it.

# native_kill [--tree] PID
#   End the background process PID ($! of this or another shell), and with
#   --tree its live descendants. On Windows a native program has ended when
#   this returns, and `wait` then reports status 127.
#
# A plain `kill` must not reach a native program on Windows. MSYS2 ends the
# program and every process below it by parent PID, without comparing ages
# (exit_process_tree in winsup/cygwin/include/cygwin/exit_process.h). Windows
# reuses PIDs and never clears a dead parent's PID, so a program that got the
# PID of the dead parent of wininit.exe took the services and the CI runner
# with it. `kill -f`, Ctrl-C and an expired `timeout` take the same path, so
# `timeout` is only a last resort for a native program that hangs.
#
# The MSYS2 process that started a native program keeps a handle to it, so
# /proc/PID/winpid cannot name another process while it is readable. A process
# that took the Windows PID later than that also started later: it is refused.
# The open handle then pins the PID until the program is gone.
#
# Kills run in parallel. Windows PowerShell has no startup profile that parallel
# exits can corrupt, unlike pwsh; only .NET in pwsh can end a tree, and it
# compares start times there.
native_kill() {
    _nk_shell=powershell.exe _nk_tree=
    [ "$1" != --tree ] || { _nk_shell=pwsh _nk_tree='$true'; shift; }
    if [ ! -r "/proc/$1/winpid" ]; then
        kill "$1"
        return
    fi
    _nk_time=$(date +%s%3N) || return 1
    _nk_exe=$(readlink "/proc/$1/exe") && _nk_winpid=$(cat "/proc/$1/winpid") || return 1
    # MSYS2's own programs, such as a background subshell, take real signals.
    case $_nk_tree:$_nk_exe in :/usr/bin/* | :/bin/*) kill "$1"; return ;; esac
    "$_nk_shell" -NoLogo -NoProfile -NonInteractive -Command "
        \$ErrorActionPreference = 'Stop'
        try { \$p = [Diagnostics.Process]::GetProcessById($_nk_winpid); \$null = \$p.SafeHandle } catch { exit 1 }
        if (([DateTimeOffset]\$p.StartTime).ToUnixTimeMilliseconds() -gt $_nk_time) { exit 1 }
        \$p.Kill($_nk_tree)
        if (-not \$p.WaitForExit(10000)) { exit 1 }" </dev/null >/dev/null
}
