namespace Process

/-- Process environment policy for spawned children.
    - `inherit overrides`: inherit parent `environ` and apply ordered `(key, some val)` sets and
      `(key, none)` unsets (last-wins per key).
    - `clear vars`: start from an empty environment containing only `vars` (last-wins per key). -/
inductive EnvPolicy where
  | inherit (overrides : Array (String × Option String) := #[])
  | clear   (vars : Array (String × String) := #[])
  deriving Repr, BEq

instance : Inhabited EnvPolicy := ⟨.inherit #[]⟩

/-- Standard input configuration for one-shot process execution. -/
inductive Stdin where
  /-- Redirect stdin from `/dev/null` (immediate EOF). -/
  | null
  /-- Feed raw bytes to child stdin asynchronously via a pipe, closing on EOF.
      Note: an empty `ByteArray` is fast-pathed to `/dev/null` (immediate EOF). -/
  | bytes   (data : ByteArray)
  /-- Redirect stdin from an existing file (opened in the parent before `chdir(cwd)`,
      so relative paths resolve against the parent's current working directory). -/
  | file    (path : System.FilePath)
  /-- Inherit the parent's stdin descriptor (note: children run in a new session via `setsid`). -/
  | inherit
  deriving Repr, BEq

instance : Inhabited Stdin := ⟨.null⟩

/-- Standard output configuration for one-shot process execution. -/
inductive StdoutTarget where
  /-- Capture stdout into memory up to `maxBytes` (default 4 MiB); excess bytes are drained and discarded. -/
  | capture (maxBytes : Nat := 4 * 1024 * 1024)
  /-- Stream stdout directly to `path` (truncated unless `append := true`).
      Opened in the parent before `chdir(cwd)`, so relative paths resolve against
      the parent's current working directory. -/
  | file    (path : System.FilePath) (append : Bool := false)
  /-- Redirect stdout to `/dev/null`. -/
  | discard
  /-- Inherit the parent's stdout descriptor. -/
  | inherit
  deriving Repr, BEq

instance : Inhabited StdoutTarget := ⟨.capture⟩

/-- Standard error configuration for one-shot process execution. -/
inductive StderrTarget where
  /-- Capture stderr into memory up to `maxBytes` (default 4 MiB); excess bytes are drained and discarded. -/
  | capture  (maxBytes : Nat := 4 * 1024 * 1024)
  /-- Stream stderr directly to `path` (truncated unless `append := true`).
      Opened in the parent before `chdir(cwd)`, so relative paths resolve against
      the parent's current working directory. -/
  | file     (path : System.FilePath) (append : Bool := false)
  /-- Merge stderr into whatever target stdout is routed to (`2>&1`). -/
  | toStdout
  /-- Redirect stderr to `/dev/null`. -/
  | discard
  /-- Inherit the parent's stderr descriptor. -/
  | inherit
  deriving Repr, BEq

instance : Inhabited StderrTarget := ⟨.capture⟩

/-- Optional child-to-parent monotonic phase-timing control pipe on child fd 3.
    The parent sets `envVar = "3"` in the child environment; the child may write
    `READY\n` and optionally `DONE\n` to fd 3 to bracket steady-state execution
    using the parent's monotonic clock. -/
structure PhaseTimingConfig where
  envVar : String := "PROCESS_TIMING_FD"
  deriving Repr, BEq

instance : Inhabited PhaseTimingConfig := ⟨{}⟩

/-- Monotonic phase breakdown observed when a child emits `READY\n` (and optionally `DONE\n`)
    on the phase-timing control pipe. Always satisfies `startupNs + steadyNs + teardownNs == wallNs`. -/
structure PhaseTiming where
  startupNs  : Nat
  steadyNs   : Nat
  teardownNs : Nat
  sawDone    : Bool
  deriving Repr, BEq, Inhabited

/-- CPU, memory, and hardware counter telemetry collected for a process.
    On macOS, `instructions`/`cycles` and `pCore*` come from `proc_pid_rusage`
    (`RUSAGE_INFO_V6`/`V4`) and track the direct child task, whereas `userNs`/`sysNs`
    include reaped descendants. `pCoreCycles = some 0` on a heterogeneous host
    is distinct from `none` (non-heterogeneous host or counters unavailable). -/
structure ResourceUsage where
  userNs            : Nat := 0
  sysNs             : Nat := 0
  peakMemBytes      : Nat := 0
  instructions      : Option Nat := none
  cycles            : Option Nat := none
  pCoreInstructions : Option Nat := none
  pCoreCycles       : Option Nat := none
  deriving Repr, BEq, Inhabited

/-- Total user + system CPU time in nanoseconds. -/
def ResourceUsage.cpuNs (u : ResourceUsage) : Nat :=
  u.userNs + u.sysNs

/-- Instructions per cycle scaled by 100 (e.g. `246` = `2.46 IPC`), when hardware counters are available. -/
def ResourceUsage.ipcX100 (u : ResourceUsage) : Option Nat :=
  match u.instructions, u.cycles with
  | some inst, some cyc => if inst > 0 && cyc > 0 then some ((inst * 100) / cyc) else none
  | _, _                => none

/-- Percentage of CPU cycles executed on Performance cores in basis points (`0..10000`),
    populated on heterogeneous Apple Silicon hosts via `RUSAGE_INFO_V6`. -/
def ResourceUsage.pCoreShareBps (u : ResourceUsage) : Option Nat :=
  match u.pCoreCycles, u.cycles with
  | some pCyc, some cyc => if cyc > 0 then some (min 10000 ((pCyc * 10000) / cyc)) else none
  | _, _                => none

/-- Algebraic termination status of a process, distinguishing signal termination (`SIGHUP = 1`)
    from spawn failure (`errno`) and normal exits (`0..255`). -/
inductive ExitStatus where
  | exited      (code : UInt8)
  | signaled    (signal : UInt8)
  | spawnFailed (errno : Int)
  | unknown
  deriving Repr, BEq

instance : Inhabited ExitStatus := ⟨.unknown⟩

def ExitStatus.succeeded : ExitStatus → Bool
  | .exited 0 => true
  | _         => false

instance : ToString ExitStatus where
  toString
    | .exited c      => s!"exited({c})"
    | .signaled s    => s!"signaled({s})"
    | .spawnFailed e => s!"spawnFailed(errno={e})"
    | .unknown       => "unknown"

/-- Signed exit-code view: `>= 0` for normal exit, `-sig` for signal termination, `-1` for spawn/unknown error. -/
def ExitStatus.toInt : ExitStatus → Int
  | .exited c      => Int.ofNat c.toNat
  | .signaled s    => -(Int.ofNat s.toNat)
  | .spawnFailed _ => -1
  | .unknown       => -1

def ExitStatus.exitCode? : ExitStatus → Option UInt8
  | .exited c => some c
  | _         => none

def ExitStatus.signal? : ExitStatus → Option UInt8
  | .signaled s => some s
  | _           => none

def ExitStatus.spawnErrno : ExitStatus → Int
  | .spawnFailed e => e
  | _              => 0

/-- Configuration options for one-shot process execution. -/
structure ExecOptions where
  cwd          : Option System.FilePath := none
  env          : EnvPolicy := .inherit #[]
  stdin        : Stdin := .null
  stdout       : StdoutTarget := .capture
  stderr       : StderrTarget := .capture
  /-- Optional wall-clock timeout in milliseconds (`none` = wait indefinitely; `some 0` = immediate timeout). -/
  timeoutMs    : Option Nat := none
  /-- Timeout escalation grace window in milliseconds: `0` sends immediate `SIGKILL` to the process group;
      `> 0` sends `SIGTERM` first, waits up to `killGraceMs`, then escalates to `SIGKILL`. -/
  killGraceMs  : Nat := 0
  phaseTiming  : Option PhaseTimingConfig := none
  /-- macOS Apple Silicon only: opt-in to promoting parent QoS and launching via `/usr/sbin/taskpolicy -a --`.
      Caveat: because `/usr/sbin/taskpolicy` is SIP-protected, macOS `dyld` strips `DYLD_*`
      environment variables when `preferPCores := true`. -/
  preferPCores : Bool := false
  deriving Repr, BEq, Inhabited

/-- Command specification combining executable, arguments, and `ExecOptions`.
    Supports both record syntax `{ cmd := "git", args := #["status"], timeoutMs := some 5000 }`
    and fluent `with*` / `arg` builder pipelines. -/
structure Command extends ExecOptions where
  cmd  : String
  args : Array String := #[]
  deriving Repr, BEq, Inhabited

def Command.new (cmd : String) (args : Array String := #[]) : Command :=
  { cmd, args }

def Command.ofArgv (argv : Array String) (opts : ExecOptions := {}) : Option Command :=
  match argv[0]? with
  | none     => none
  | some cmd => some { opts with cmd, args := argv.extract 1 argv.size }

def Command.toArgv (c : Command) : Array String :=
  #[c.cmd] ++ c.args

def Command.arg (c : Command) (a : String) : Command :=
  { c with args := c.args.push a }

def Command.appendArgs (c : Command) (xs : Array String) : Command :=
  { c with args := c.args ++ xs }

def Command.withCwd (c : Command) (dir : System.FilePath) : Command :=
  { c with cwd := some dir }

def Command.withEnvPolicy (c : Command) (p : EnvPolicy) : Command :=
  { c with env := p }

def Command.clearEnv (c : Command) : Command :=
  { c with env := .clear #[] }

/-- Set environment variable `k = v`, working cleanly on both `EnvPolicy.inherit` and `EnvPolicy.clear`. -/
def Command.setEnv (c : Command) (k v : String) : Command :=
  let env' := match c.env with
    | .inherit ovs => .inherit (ovs.push (k, some v))
    | .clear vars  => .clear (vars.push (k, v))
  { c with env := env' }

/-- Set multiple environment variables in order. -/
def Command.setEnvs (c : Command) (kvs : Array (String × String)) : Command :=
  kvs.foldl (fun acc (k, v) => acc.setEnv k v) c

/-- Unset environment variable `k`, working cleanly on both `EnvPolicy.inherit` and `EnvPolicy.clear`. -/
def Command.unsetEnv (c : Command) (k : String) : Command :=
  let env' := match c.env with
    | .inherit ovs => .inherit (ovs.push (k, none))
    | .clear vars  => .clear (vars.filter fun (ek, _) => ek != k)
  { c with env := env' }

def Command.unsetEnvs (c : Command) (ks : Array String) : Command :=
  ks.foldl (fun acc k => acc.unsetEnv k) c

def Command.withStdin (c : Command) (s : Stdin) : Command :=
  { c with stdin := s }

def Command.withStdinBytes (c : Command) (bs : ByteArray) : Command :=
  { c with stdin := .bytes bs }

def Command.withStdinText (c : Command) (s : String) : Command :=
  { c with stdin := .bytes s.toUTF8 }

def Command.withStdinFile (c : Command) (path : System.FilePath) : Command :=
  { c with stdin := .file path }

def Command.withStdout (c : Command) (t : StdoutTarget) : Command :=
  { c with stdout := t }

def Command.withStderr (c : Command) (t : StderrTarget) : Command :=
  { c with stderr := t }

def Command.withStderrToStdout (c : Command) : Command :=
  { c with stderr := .toStdout }

/-- Inherit parent stdin, stdout, and stderr (interactive / passthrough child execution). -/
def Command.withInheritStdio (c : Command) : Command :=
  { c with stdin := .inherit, stdout := .inherit, stderr := .inherit }

def Command.withTimeoutMs (c : Command) (ms : Nat) : Command :=
  { c with timeoutMs := some ms }

def Command.withNoTimeout (c : Command) : Command :=
  { c with timeoutMs := none }

def Command.withKillGraceMs (c : Command) (ms : Nat) : Command :=
  { c with killGraceMs := ms }

def Command.withPhaseTiming (c : Command) (cfg : PhaseTimingConfig := {}) : Command :=
  { c with phaseTiming := some cfg }

def Command.withPreferPCores (c : Command) (enable : Bool := true) : Command :=
  { c with preferPCores := enable }

/-- Complete outcome of a one-shot process execution.
    Raw captured outputs are stored in `stdoutBytes` / `stderrBytes`; UTF-8 decoded views are
    available via `stdout`, `stderr`, `stdout?`, `stderr?`, `stdoutTrimmed`, and `stderrTrimmed`. -/
structure ExecResult where
  status          : ExitStatus
  timedOut        : Bool
  wallNs          : Nat
  phaseTiming     : Option PhaseTiming := none
  usage           : ResourceUsage := {}
  stdoutTruncated : Bool
  stderrTruncated : Bool
  stdoutBytes     : ByteArray
  stderrBytes     : ByteArray
  deriving Repr, BEq, Inhabited

def ExecResult.succeeded (r : ExecResult) : Bool :=
  !r.timedOut && r.status == .exited 0

/-- Signed exit code view (`>= 0` for normal exit, `-sig` for signal termination, `-1` for spawn/unknown error).
    Prefer `status` or `exitCode?` when distinguishing signals from spawn failures. -/
def ExecResult.exitCode (r : ExecResult) : Int :=
  r.status.toInt

/-- Normal exit code (`0..255`), or `none` if signaled, failed to spawn, or unknown. -/
def ExecResult.exitCode? (r : ExecResult) : Option UInt8 :=
  r.status.exitCode?

def ExecResult.signal? (r : ExecResult) : Option UInt8 :=
  r.status.signal?

def ExecResult.spawnErrno (r : ExecResult) : Int :=
  r.status.spawnErrno

def ExecResult.stdout (r : ExecResult) : String :=
  String.fromUTF8Lossy r.stdoutBytes

def ExecResult.stderr (r : ExecResult) : String :=
  String.fromUTF8Lossy r.stderrBytes

def ExecResult.stdout? (r : ExecResult) : Option String :=
  String.fromUTF8? r.stdoutBytes

def ExecResult.stderr? (r : ExecResult) : Option String :=
  String.fromUTF8? r.stderrBytes

def ExecResult.stdoutTrimmed (r : ExecResult) : String :=
  r.stdout.trimAscii.toString

def ExecResult.stderrTrimmed (r : ExecResult) : String :=
  r.stderr.trimAscii.toString

/-- Steady-state wall time when `READY\n` was observed on the phase-timing pipe, else full `wallNs`. -/
def ExecResult.effectiveWallNs (r : ExecResult) : Nat :=
  (r.phaseTiming.map (·.steadyNs)).getD r.wallNs

def ExecResult.cpuNs (r : ExecResult) : Nat :=
  r.usage.cpuNs

def ExecResult.peakMemBytes (r : ExecResult) : Nat :=
  r.usage.peakMemBytes

def ExecResult.ipcX100 (r : ExecResult) : Option Nat :=
  r.usage.ipcX100

def ExecResult.pCoreShareBps (r : ExecResult) : Option Nat :=
  r.usage.pCoreShareBps

/-- Concise diagnostic summary clipping stderr (and stdout fallback) for error reporting. -/
def ExecResult.errSummary (r : ExecResult) : String :=
  let clip (s : String) (cap : Nat) : String :=
    if s.length <= cap then s
    else "...\n" ++ (s.drop (s.length - cap)).toString
  let e := r.stderr.trimAscii.toString
  let o := r.stdout.trimAscii.toString
  let out :=
    if !e.isEmpty && !o.isEmpty then s!"{clip e 1000}\n[stdout]\n{clip o 1000}"
    else if !e.isEmpty then clip e 2000
    else clip o 2000
  let metaStr := s!"exit={r.exitCode}, errno={r.spawnErrno}, timedOut={r.timedOut}"
  if out.isEmpty then s!"({metaStr})" else s!"({metaStr}): {out}"

/-- Structured failure returned by checked execution (`Command.run`, `ExecResult.check`). -/
inductive ExecError where
  | spawnFailed (errno : Int) (result : ExecResult)
  | timedOut    (result : ExecResult)
  | nonZeroExit (status : ExitStatus) (result : ExecResult)
  deriving Repr, BEq

def ExecError.result : ExecError → ExecResult
  | .spawnFailed _ r => r
  | .timedOut r      => r
  | .nonZeroExit _ r => r

instance : ToString ExecError where
  toString
    | .spawnFailed _ r => s!"process spawn failed {r.errSummary}"
    | .timedOut r      => s!"process timed out {r.errSummary}"
    | .nonZeroExit _ r => s!"process failed {r.errSummary}"

def ExecResult.check (r : ExecResult) : Except ExecError ExecResult :=
  match r.status with
  | .spawnFailed e => .error (.spawnFailed e r)
  | _ =>
    if r.timedOut then .error (.timedOut r)
    else if r.status == .exited 0 then .ok r
    else .error (.nonZeroExit r.status r)

end Process
