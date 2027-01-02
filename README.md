# lean-process

A library for process execution & IPC related functionality for Lean.

## Installation

Add `process` to your `lakefile.lean`:

```lean
require process from git
  "https://github.com/Julian/lean-process" @ "v2026.12.0"
```

Or `lakefile.toml`:

```toml
[[require]]
name = "process"
git = "https://github.com/Julian/lean-process"
rev = "v2026.12.0"
```

The C99 POSIX shim (`extern_lib libprocess_shim`) compiles and links automatically via Lake.

## Quickstart

### One-shot commands

```lean
import Process

open Process

def exampleExec : IO Unit := do
  -- Throw IO.Error on non-zero exit / timeout / spawn failure:
  let sha ← (Command.new "git" |>.appendArgs #["rev-parse", "--short", "HEAD"]
    |>.withTimeoutMs 5000).output
  IO.println s!"HEAD = {sha.trimAscii}"

  -- Structured Except ExecError ExecResult:
  match ← (Command.new "/bin/cat"
      |>.withStdinText "hello from lean-process\n"
      |>.clearEnv
      |>.setEnv "LC_ALL" "C"
      |>.withTimeoutMs 2000
      |>.withKillGraceMs 250).run with
  | .ok res =>
    IO.println s!"wall={res.wallNs}ns stdout={res.stdoutTrimmed}"
  | .error err =>
    IO.eprintln s!"failed: {err}"

  -- Interactive / passthrough stdio:
  let st ← (Command.new "git" |>.arg "status").status
  IO.println s!"status = {st}"
```

### Persistent line-framed worker

```lean
import Process

open Process

def exampleWorker : IO Unit := do
  let res ← Worker.withWorker #["/bin/cat"] (graceMs := 1000) fun w => do
    let _ ← w.writeLine "ping" (some 5000)
    w.readLine (some 5000)
  IO.println s!"reply = {repr res}"
```

### Advisory locks and atomic writes

```lean
import Process

open Process

def exampleLockAndAtomic (dir : System.FilePath) : IO Unit := do
  let res ← Lock.withExclusive (dir / ".state.lock") do
    FS.writeFileAtomic (dir / "state.json") "{\"ok\":true}\n".toUTF8 (overwrite := true)
  IO.println s!"write = {repr res}"
```

### Phase-timing control pipe

When `phaseTiming := some { envVar := "PROCESS_TIMING_FD" }` (or a custom variable such as
`"MEL_TIMING_FD"`) is configured, the parent creates a pipe inherited on child fd 3 and sets
`envVar = "3"` in the child environment. A cooperating child writes `READY\n` once startup/warmup
completes and optionally `DONE\n` before teardown. The parent timestamps both on its own monotonic
clock so `pt.startupNs + pt.steadyNs + pt.teardownNs == res.wallNs`.

## Platform & Namespace Notes

- **Namespace coexistence with `open IO`**: Lean 4's `Init.System.IO` defines `IO.Process`
  (`run`, `output`, `spawn`) and `IO.FS`. If a module has `open IO` in scope alongside
  `import Process`, qualify top-level calls as `_root_.Process.run` / `_root_.Process.output`
  (or avoid opening both `IO` and `Process`).
- **macOS Apple Silicon `preferPCores`**: Defaults to `false`. When enabled (`preferPCores := true`),
  promotes parent QoS and launches children via `/usr/sbin/taskpolicy -a --` on heterogeneous
  Apple Silicon hosts. Because `/usr/sbin/taskpolicy` is SIP-protected, macOS `dyld` strips
  `DYLD_*` environment variables when `preferPCores := true`.
- **Hardware counters & `rusage` telemetry**: One-shot executions always collect passive exit-time
  `wait4` OS counters (`userNs`, `sysNs`, `peakMemBytes`, `minorFaults`, `majorFaults`,
  `volCtxSwitches`, `involCtxSwitches`) with zero periodic polling and zero pre-exec handshake
  overhead. Active instrumentation is opt-in via `ExecOptions.telemetry` (`TelemetryConfig`):
  set `hardwareCounters := true` (or `Command.withHardwareCounters`) for CPU `instructions` and
  `cycles` via `proc_pid_rusage` on macOS and `perf_event_open(2)` on Linux (when permitted by the
  kernel/PMU, with a one-time host probe), and `processGroupMemory := true` (or
  `Command.withProcessGroupMemory`) for periodic process-group anonymous/physical memory polling
  (`anonPeakMemBytes`). Use `TelemetryConfig.all` / `Command.withTelemetry` to enable both.
- **Child stack size (`minStackBytes`)**: Best-effort, raise-only pre-`execve` `RLIMIT_STACK` boost
  (supported on both `ExecOptions` and `Worker.Options`), clamped to `rlim_max` without lowering
  below the inherited soft limit and without mutating the parent process's `RLIMIT_STACK`.
- **Relative file redirects**: `Stdin.file`, `StdoutTarget.file`, and `StderrTarget.file` are
  opened in the parent before `chdir(cwd)`, so relative paths resolve against the parent's current
  working directory.
- **Supported platforms**: POSIX (macOS, Linux, and BSDs). Windows is not currently supported.

## Development & Verification

```bash
# Strict build (Lean warningAsError + C -Werror) and test suite
lake -R -Kwfail=true build Process process-test process-bench
lake -Kwfail=true test

# C shim UndefinedBehaviorSanitizer tests (macOS)
LEAN_CC=/usr/bin/cc UBSAN_OPTIONS=print_stacktrace=1:halt_on_error=1 \
  LIBRARY_PATH="$(lake env lean --print-prefix)/lib" \
  lake -R -Kwfail=true -Ksanitize=ubsan build Process process-test
LEAN_CC=/usr/bin/cc UBSAN_OPTIONS=print_stacktrace=1:halt_on_error=1 \
  LIBRARY_PATH="$(lake env lean --print-prefix)/lib" \
  lake -Kwfail=true -Ksanitize=ubsan test

# Pre-commit hooks, workflow security audit, and Actions lockfile check
prek run --all-files
zizmor --no-progress --pedantic --strict-collection .
gh actions-lock --verify
```

### Documentation (Verso)

All library docstrings in `Process/*.lean` are compiled with Lean's built-in Verso checker
(`doc.verso = true`, `doc.verso.module = true`, zero external dependencies for downstream users).

A standalone nested Verso manual package lives in `docs/` (`docs/lakefile.toml`) and is published
to GitHub Pages via `.github/workflows/docs.yml`. To build and preview it locally:

```bash
lake -d docs build process-manual
lake -d docs exe process-manual --output docs/_out
python3 -m http.server -d docs/_out/html-multi 8000
```

### Self-benchmarking & profiling with Melpomene

`lean-process` includes `Bench/Main.lean` (`process-bench`) and `melpomene.toml` so its hot paths
(`argv`, `exec-echo`, `exec-pipe`, `worker-ipc`, `atomic-fs`) can be profiled and benchmarked
standalone with [Melpomene](https://github.com/Julian/Melpomene):

```bash
mel diagnose --bench argv
mel diagnose --bench argv --scale
mel diagnose --bench worker-ipc --scale
mel probe --bench argv --reps 2
mel compare --bench argv --blocks 16
```
