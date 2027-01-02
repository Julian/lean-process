import VersoManual
import Process
import ProcessManual.Exec
import ProcessManual.Worker
import ProcessManual.Filesystem
import ProcessManual.ArgvEnv

open Verso.Genre Manual
open Verso.Genre.Manual.InlineLean

#doc (Manual) "process: POSIX Process Execution and IPC for Lean 4" =>
%%%
shortTitle := "process"
authors := ["Julian Berman"]
tag := "top"
%%%

`process` (`Julian/lean-process`) is a zero-dependency Lean 4 + C99 POSIX library providing
session-isolated process execution, persistent line-framed worker IPC, advisory `flock` file
locking, symlink-safe POSIX filesystem utilities, shell-style `argv` quoting/splitting, and
`PATH`/environment helpers.

It was originally extracted from [Melpomene](https://github.com/Julian/Melpomene) and generalized
for standalone reuse across Lean 4 systems and tooling projects.

# Installation
%%%
tag := "installation"
file := "installation"
%%%

Add `process` to your `lakefile.lean`:

```
require process from git
  "https://github.com/Julian/lean-process" @ "v2026.12.0"
```

Or to `lakefile.toml`:

```
[[require]]
name = "process"
git = "https://github.com/Julian/lean-process"
rev = "v2026.12.0"
```

Lake compiles and links the C99 POSIX shim (`extern_lib libprocess_shim`) automatically with zero
extra linker flags.

# Quickstart
%%%
tag := "quickstart"
file := "quickstart"
%%%

Add `import Process` at the top of your module. Every snippet below is type-checked directly
against the `Process` library when building this manual.

```lean
open Process

def showGitHead : IO Unit := do
  let sha ← (Command.new "git"
    |>.appendArgs #["rev-parse", "--short", "HEAD"]
    |>.withTimeoutMs 5000).output
  IO.println s!"HEAD = {sha.trimAscii}"

def runIsolatedCat : IO Unit := do
  let cmd := Command.new "/bin/cat"
    |>.withStdinText "hello from process\n"
    |>.clearEnv
    |>.setEnv "LC_ALL" "C"
    |>.withTimeoutMs 2000
    |>.withKillGraceMs 250
  match ← cmd.run with
  | .ok res =>
    IO.println s!"wall={res.wallNs}ns"
    IO.println res.stdoutTrimmed
  | .error err =>
    IO.eprintln s!"failed: {err}"

def pingWorker : IO Unit := do
  let res ← Worker.withWorker #["/bin/cat"]
    (graceMs := 1000) fun w => do
      let _ ← w.writeLine "ping" (some 5000)
      w.readLine (some 5000)
  IO.println s!"reply = {repr res}"
```

# Platform and Namespace Notes
%%%
tag := "platform-notes"
file := "platform-notes"
%%%

* *Namespace coexistence with `open IO`*: Lean 4's `Init.System.IO` also defines `IO.Process`
  (`run`, `output`, `spawn`) and `IO.FS`. If a module has `open IO` in scope alongside
  `import Process`, qualify top-level calls as `_root_.Process.run` / `_root_.Process.output`
  (or avoid opening both `IO` and `Process` in the same scope).
* *Supported platforms*: POSIX (macOS, Linux, and BSDs). On macOS, spawning uses `posix_spawn`
  with `POSIX_SPAWN_SETSID`, `POSIX_SPAWN_CLOEXEC_DEFAULT`, and `kqueue` (`EVFILT_PROC`), falling
  back to a direct-syscall `fork` + `setrlimit` + `execve` path (closing stray file descriptors to
  preserve `POSIX_SPAWN_CLOEXEC_DEFAULT` isolation) only when `minStackBytes` raises `RLIMIT_STACK`
  above the inherited soft limit; on Linux, `fork` + `execvp` + `pidfd_open` + `poll`; on BSDs,
  `pipe2(O_CLOEXEC)` + `poll`.
* *macOS Apple Silicon `preferPCores`*: Defaults to `false`. Enabling `preferPCores := true`
  promotes parent QoS and launches children through `/usr/sbin/taskpolicy -a --` on heterogeneous
  Apple Silicon hosts. Because `/usr/sbin/taskpolicy` is SIP-protected, macOS `dyld` strips
  `DYLD_*` environment variables whenever `preferPCores := true`.
* *Hardware counters and `rusage` telemetry*: One-shot executions always collect passive exit-time
  `wait4` OS counters (`userNs`, `sysNs`, `peakMemBytes`, `minorFaults`, `majorFaults`,
  `volCtxSwitches`, `involCtxSwitches`) with zero periodic polling and zero pre-exec handshake
  overhead. Active instrumentation is opt-in via `ExecOptions.telemetry` (`TelemetryConfig`):
  enable `hardwareCounters := true` (`Command.withHardwareCounters`) for CPU `instructions` and
  `cycles` via `proc_pid_rusage` on macOS and `perf_event_open(2)` on Linux (when permitted by the
  kernel/PMU, with a one-time host probe), and `processGroupMemory := true`
  (`Command.withProcessGroupMemory`) for periodic process-group anonymous/physical memory polling
  (`anonPeakMemBytes`). Use `TelemetryConfig.all` / `Command.withTelemetry` to enable both.
* *Child stack size (`minStackBytes`)*: Best-effort, raise-only pre-`execve` `RLIMIT_STACK` boost
  (supported on both `ExecOptions` and `Worker.Options`), clamped to `rlim_max` without lowering
  below the inherited soft limit and without mutating the parent process's `RLIMIT_STACK`.
* *Relative file redirects*: `Stdin.file`, `StdoutTarget.file`, and `StderrTarget.file` are opened
  in the parent before `chdir(cwd)`, so relative paths resolve against the parent's working
  directory.

{include 1 ProcessManual.Exec}

{include 1 ProcessManual.Worker}

{include 1 ProcessManual.Filesystem}

{include 1 ProcessManual.ArgvEnv}
