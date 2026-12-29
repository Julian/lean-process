# lean-process

Session-isolated POSIX process execution, persistent line-framed worker IPC,
advisory `flock` locking, safe POSIX filesystem helpers, shell-style `argv`
quoting/splitting, and `PATH`/environment utilities for Lean 4.

Built originally for [Melpomene](https://github.com/Julian/Melpomene) and
extracted into a standalone, zero-dependency Lean 4 + C99 POSIX library.

## Highlights

- **One-shot process execution (`Process.Exec`, `Process.Types`)**:
  - Fluent `Command` builder (`Command.new`, `.arg`, `.withCwd`, `.setEnv`, `.unsetEnv`, `.clearEnv`, `.withStdinBytes`, `.withStdout`, `.withStderr`, `.withTimeoutMs`, `.withKillGraceMs`) alongside direct `exec`, `run`, `output`, `outputBytes`, and `status` helpers.
  - Session isolation (`setsid` / `POSIX_SPAWN_SETSID`) with process-group reaping (`kill(-pid, SIGKILL)`) so orphaned grandchildren cannot leak or hang parent pipes.
  - Async-signal-safe `posix_spawn` on macOS (`POSIX_SPAWN_CLOEXEC_DEFAULT`, `kqueue` + `EVFILT_PROC`), `pidfd_open` + `poll` on Linux, and `pipe2(O_CLOEXEC)` + `poll` on BSDs.
  - Algebraic `ExitStatus` (`exited`, `signaled`, `spawnFailed`, `unknown`) with zero `-1` / `SIGHUP` ambiguity, plus raw `ByteArray` capture with lazy lossy/strict UTF-8 decoding and configurable byte caps (`StdoutTarget.capture maxBytes`) that keep draining without inducing `SIGPIPE`.
  - Wall-clock timeouts (`timeoutMs : Option Nat`) with optional `SIGTERM -> grace -> SIGKILL` escalation (`killGraceMs`).
  - Full stdio routing: `Stdin` (`null`, `bytes` with deadlock-free duplex I/O, `file`, `inherit`), `StdoutTarget` (`capture`, `file` truncate/append, `discard`, `inherit`), `StderrTarget` (`capture`, `file`, `toStdout` / `2>&1`, `discard`, `inherit`).
  - Optional monotonic phase-timing control pipe on child fd 3 (`PhaseTimingConfig`, `READY\n` / `DONE\n` protocol).
  - Resource usage telemetry (`ResourceUsage`: `userNs`, `sysNs`, `peakMemBytes`, plus macOS `proc_pid_rusage` `instructions`, `cycles`, `ipcX100`, and Apple Silicon `pCoreInstructions`, `pCoreCycles`, `pCoreShareBps`, plus opt-in `preferPCores`).
- **Persistent worker IPC (`Process.Worker`)**:
  - Session-isolated bidirectional workers with `writeBytes`, `writeLine`, bounded-memory line-framed `readLine` (NUL & non-UTF-8 safe, CRLF-tolerant, immediate `.lineTooLong` recovery), continuous bounded tail `stderr` draining, parent-enforced wall-clock IPC timeouts, single-flight idempotent `close`/`abort`, and monad-polymorphic `withWorker`.
- **Advisory file locking (`Process.Lock`)**:
  - Cross-process blocking and non-blocking shared/exclusive `flock` locks (`acquireExclusive`, `tryAcquireExclusive`, `acquireShared`, `tryAcquireShared`, `withExclusive`, `tryWithExclusive`, `withShared`, `tryWithShared`) with idempotent `Guard.release` and non-regular/symlink refusal.
- **Safe POSIX filesystem utilities (`Process.FS`)**:
  - `writeFileAtomic` / `writeFileAtomicInDir` (temp file + `hardLink`/`renameIfNew` no-clobber or atomic `rename`, refusing symlinked parents and non-regular targets).
  - `unlinkSymlinkSafe` (`O_DIRECTORY | O_NOFOLLOW` traversal per path component, opt-in `unlockParents`).
  - `chmodTreeNoFollow` (`O_PATH | O_NOFOLLOW` on Linux, `AT_SYMLINK_NOFOLLOW` on macOS/BSD).
  - `isExecutable`, `lstatType?`, and `supportsCowClone` (APFS `VOL_CAP_INT_CLONE` / Linux `FICLONE`).
- **Argv & environment utilities (`Process.Argv`, `Process.Env`)**:
  - `Argv.split`, `Argv.splitStrict`, `Argv.quote`, `Argv.join` (POSIX shell quoting with `splitStrict (join xs) == .ok xs` round-trip guarantee).
  - `Env.isValidKey`, `Env.isValidValue`, `Env.encodeForExec`, `Env.encodeForSpawn`, and symlink-preserving `Env.findInPath`.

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

## License

MIT — see [LICENSE](LICENSE).
