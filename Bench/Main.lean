import Process

open Process

/-!
# `lean-process` Self-Benchmark Driver (`process-bench`)

Deterministic workloads over `lean-process`'s core hot paths for benchmarking and profiling
with Melpomene (`mel diagnose`, `mel diagnose --scale`, `mel probe`, `mel compare`):
  - `argv <n>`       : `Process.Argv.join` + `Process.Argv.splitStrict` round-trip over `n` realistic command lines.
  - `exec-echo <n>`  : `n` one-shot `Process.exec` invocations capturing stdout (C shim spawn/kqueue/rusage path).
  - `exec-pipe <n>`  : `n` duplex `Stdin.bytes` + custom `EnvPolicy` invocations through `/bin/cat`.
  - `worker-ipc <n>` : `n` synchronous `writeLine` + `readLine` round-trips against a persistent `/bin/cat` `Worker`.
  - `atomic-fs <n>`  : `n` exclusive-locked `Process.FS.writeFileAtomic` updates in a temporary directory.

When `MEL_TIMING_FD` (or `PROCESS_TIMING_FD`) is set in the environment, `worker-ipc` and
`atomic-fs` emit `READY\n` after fixture setup/warmup and `DONE\n` before teardown so Melpomene
and `Process.PhaseTimingConfig` can isolate steady-state latency cleanly.
-/

private def openTimingHandle? : IO (Option IO.FS.Handle) := do
  let fdStr? := (← IO.getEnv "MEL_TIMING_FD").orElse fun _ => none
  let fdStr? ← match fdStr? with
    | some s => pure (some s)
    | none   => IO.getEnv "PROCESS_TIMING_FD"
  let some fdStr := fdStr? | return none
  let trimmed := fdStr.trimAscii.toString
  if trimmed.isEmpty || !trimmed.all Char.isDigit then return none
  for pfx in #["/dev/fd/", "/proc/self/fd/"] do
    match ← (IO.FS.Handle.mk ⟨pfx ++ trimmed⟩ .append).toBaseIO with
    | .ok h    => return some h
    | .error _ => continue
  return none

private def emitTimingSignal (h? : Option IO.FS.Handle) (msg : String) : IO Unit := do
  if let some h := h? then
    try
      h.putStr msg
      h.flush
    catch _ => pure ()

private def benchArgv (n : Nat) : IO UInt32 := do
  let templates : Array (Array String) := #[
    #["/usr/bin/env", "FOO=bar baz", "python3", "-c", "print('hello world')"],
    #["git", "-c", "core.fsmonitor=false", "commit", "-m", "fix: handle \"quotes\" & 'apostrophes'"],
    #["./run", "--filter", "is_valid+openapi,!zuora", "--arg", "path/with spaces/file\\1.json", ""]
  ]
  let mut totalTokens : Nat := 0
  let mut totalChars : Nat := 0
  for i in [0:n] do
    let xs := templates[i % templates.size]!
    let joined := Argv.join xs
    match Argv.splitStrict joined with
    | .ok parsed =>
      totalTokens := totalTokens + parsed.size
      totalChars := totalChars + joined.length
    | .error e =>
      IO.eprintln s!"error: {e}"
      return 1
  IO.println s!"argv n={n} tokens={totalTokens} chars={totalChars}"
  return 0

private def benchExecEcho (n : Nat) : IO UInt32 := do
  let mut totalBytes : Nat := 0
  for _ in [0:n] do
    let r ← Process.exec "/bin/echo" #["lean-process-bench"] { timeoutMs := some 5000 }
    if !r.succeeded then
      IO.eprintln s!"error: exec failed {r.errSummary}"
      return 1
    totalBytes := totalBytes + r.stdoutBytes.size
  IO.println s!"exec-echo n={n} bytes={totalBytes}"
  return 0

private def benchExecPipe (n : Nat) : IO UInt32 := do
  let payload := ByteArray.mk (Array.replicate (32 * 1024) 0x62)
  let envOvs : Array (String × Option String) := #[
    ("PROC_BENCH_A", some "alpha"),
    ("PROC_BENCH_B", some "beta"),
    ("PROC_BENCH_C", some "gamma"),
    ("PROC_BENCH_DROP", none)
  ]
  let opts : ExecOptions := {
    stdin := .bytes payload
    env := .inherit envOvs
    timeoutMs := some 5000
  }
  let mut totalBytes : Nat := 0
  for _ in [0:n] do
    let r ← Process.exec "/bin/cat" #[] opts
    if !r.succeeded || r.stdoutBytes.size != payload.size then
      IO.eprintln s!"error: exec-pipe failed {r.errSummary}"
      return 1
    totalBytes := totalBytes + r.stdoutBytes.size
  IO.println s!"exec-pipe n={n} bytes={totalBytes}"
  return 0

private def benchWorkerIpc (n : Nat) : IO UInt32 := do
  let timing? ← openTimingHandle?
  let payload := "{\"cmd\":\"ping\",\"payload\":\"lean-process-ipc-benchmark-frame-0123456789\"}"
  let res ← Worker.withWorker #["/bin/cat"] (graceMs := 2000) fun w => do
    -- One untimed warmup round-trip before READY\n to isolate steady-state IPC latency.
    if !(← w.writeLine payload (some 5000)) then
      throw <| IO.userError "worker warmup writeLine failed"
    match ← w.readLine (some 5000) with
    | .line _ => pure ()
    | other   => throw <| IO.userError s!"unexpected worker warmup readLine: {repr other}"
    emitTimingSignal timing? "READY\n"
    let mut bytes : Nat := 0
    for _ in [0:n] do
      if !(← w.writeLine payload (some 5000)) then
        throw <| IO.userError "worker writeLine failed"
      match ← w.readLine (some 5000) with
      | .line s => bytes := bytes + s.utf8ByteSize
      | other   => throw <| IO.userError s!"unexpected worker readLine: {repr other}"
    emitTimingSignal timing? "DONE\n"
    return bytes
  match res with
  | .ok bytes =>
    IO.println s!"worker-ipc n={n} bytes={bytes}"
    return 0
  | .error e =>
    IO.eprintln s!"error: {e}"
    return 1

private def benchAtomicFs (n : Nat) : IO UInt32 := do
  let timing? ← openTimingHandle?
  let payload := ByteArray.mk (Array.replicate 2048 0x61)
  IO.FS.withTempDir fun rawDir => do
    let dir ← IO.FS.realPath rawDir
    let lockPath := dir / ".bench.lock"
    let targetPath := dir / "state.bin"
    emitTimingSignal timing? "READY\n"
    let mut okCount : Nat := 0
    for _ in [0:n] do
      let step ← Lock.withExclusive lockPath do
        FS.writeFileAtomic targetPath payload (overwrite := true)
      match step with
      | .ok .ok => okCount := okCount + 1
      | .ok other =>
        IO.eprintln s!"error: writeFileAtomic returned {repr other}"
        return 1
      | .error e =>
        IO.eprintln s!"error: lock failed: {e}"
        return 1
    emitTimingSignal timing? "DONE\n"
    IO.println s!"atomic-fs n={n} writes={okCount}"
    return 0

def main (args : List String) : IO UInt32 := do
  match args with
  | ["argv", nStr] =>
    match nStr.toNat? with
    | some n => benchArgv n
    | none   => IO.eprintln s!"error: invalid size '{nStr}'"; return 1
  | ["exec-echo", nStr] =>
    match nStr.toNat? with
    | some n => benchExecEcho n
    | none   => IO.eprintln s!"error: invalid size '{nStr}'"; return 1
  | ["exec-pipe", nStr] =>
    match nStr.toNat? with
    | some n => benchExecPipe n
    | none   => IO.eprintln s!"error: invalid size '{nStr}'"; return 1
  | ["worker-ipc", nStr] =>
    match nStr.toNat? with
    | some n => benchWorkerIpc n
    | none   => IO.eprintln s!"error: invalid size '{nStr}'"; return 1
  | ["atomic-fs", nStr] =>
    match nStr.toNat? with
    | some n => benchAtomicFs n
    | none   => IO.eprintln s!"error: invalid size '{nStr}'"; return 1
  | _ =>
    IO.eprintln "usage: process-bench <argv|exec-echo|exec-pipe|worker-ipc|atomic-fs> <n>"
    return 1
