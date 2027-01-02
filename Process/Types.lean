module

/-!
# Core Process Types ({lit}`Process.Types`)

Configuration types ({lit}`EnvPolicy`, {lit}`Stdin`, {lit}`StdoutTarget`, {lit}`StderrTarget`,
{lit}`PhaseTimingConfig`, {lit}`TelemetryConfig`, {lit}`ExecOptions`), the fluent {lit}`Command` builder, and outcome types
({lit}`ExitStatus`, {lit}`PhaseTiming`, {lit}`ResourceUsage`, {lit}`ExecResult`, {lit}`ExecError`).
-/

public section

namespace Process

/-- Process environment policy for spawned children.
* {lit}`inherit overrides`: inherit the parent {lit}`environ` and apply ordered {lit}`(key, some val)` sets
  and {lit}`(key, none)` unsets (last-wins per key).
* {lit}`clear vars`: start from an empty environment containing only {lit}`vars` (last-wins per key). -/
inductive EnvPolicy where
  /-- Inherit the parent {lit}`environ` and apply ordered {lit}`(key, some val)` sets and {lit}`(key, none)` unsets (last-wins per key). -/
  | inherit (overrides : Array (String × Option String) := #[])
  /-- Start from an empty environment containing only {name}`vars` (last-wins per key). -/
  | clear   (vars : Array (String × String) := #[])
  deriving Repr, BEq

instance : Inhabited EnvPolicy := ⟨.inherit #[]⟩

/-- Standard input configuration for one-shot process execution. -/
inductive Stdin where
  /-- Redirect stdin from {lit}`/dev/null` (immediate EOF). -/
  | null
  /-- Feed raw bytes to child stdin asynchronously via a pipe, closing on EOF.
      Note: an empty {name}`ByteArray` is fast-pathed to {lit}`/dev/null` (immediate EOF). -/
  | bytes   (data : ByteArray)
  /-- Redirect stdin from an existing file (opened in the parent before {lit}`chdir(cwd)`,
      so relative paths resolve against the parent's current working directory). -/
  | file    (path : System.FilePath)
  /-- Inherit the parent's stdin descriptor (note: children run in a new session via {lit}`setsid`). -/
  | inherit
  deriving Repr, BEq

instance : Inhabited Stdin := ⟨.null⟩

/-- Standard output configuration for one-shot process execution. -/
inductive StdoutTarget where
  /-- Capture stdout into memory up to {name}`maxBytes` (default 4 MiB); excess bytes are drained and discarded. -/
  | capture (maxBytes : Nat := 4 * 1024 * 1024)
  /-- Stream stdout directly to {name}`path` (truncated unless {lean}`append` is {lean}`true`).
      Opened in the parent before {lit}`chdir(cwd)`, so relative paths resolve against
      the parent's current working directory. -/
  | file    (path : System.FilePath) (append : Bool := false)
  /-- Redirect stdout to {lit}`/dev/null`. -/
  | discard
  /-- Inherit the parent's stdout descriptor. -/
  | inherit
  deriving Repr, BEq

instance : Inhabited StdoutTarget := ⟨.capture⟩

/-- Standard error configuration for one-shot process execution. -/
inductive StderrTarget where
  /-- Capture stderr into memory up to {name}`maxBytes` (default 4 MiB); excess bytes are drained and discarded. -/
  | capture  (maxBytes : Nat := 4 * 1024 * 1024)
  /-- Stream stderr directly to {name}`path` (truncated unless {lean}`append` is {lean}`true`).
      Opened in the parent before {lit}`chdir(cwd)`, so relative paths resolve against
      the parent's current working directory. -/
  | file     (path : System.FilePath) (append : Bool := false)
  /-- Merge stderr into whatever target stdout is routed to ({lit}`2>&1`). -/
  | toStdout
  /-- Redirect stderr to {lit}`/dev/null`. -/
  | discard
  /-- Inherit the parent's stderr descriptor. -/
  | inherit
  deriving Repr, BEq

instance : Inhabited StderrTarget := ⟨.capture⟩

/-- Optional child-to-parent monotonic phase-timing control pipe on child fd 3.
    The parent sets {lit}`envVar = "3"` in the child environment; the child may write
    {lit}`READY\n` and optionally {lit}`DONE\n` to fd 3 to bracket steady-state execution
    using the parent's monotonic clock. -/
structure PhaseTimingConfig where
  /-- Environment variable name set to {lean}`"3"` in the child process. -/
  envVar : String := "PROCESS_TIMING_FD"
  deriving Repr, BEq

instance : Inhabited PhaseTimingConfig := ⟨{}⟩

/-- Monotonic phase breakdown observed when a child emits {lit}`READY\n` (and optionally {lit}`DONE\n`)
    on the phase-timing control pipe. Always satisfies {lit}`startupNs + steadyNs + teardownNs == wallNs`. -/
structure PhaseTiming where
  /-- Monotonic nanoseconds from spawn until {lit}`READY\n` was received. -/
  startupNs  : Nat
  /-- Monotonic nanoseconds from {lit}`READY\n` until {lit}`DONE\n` (or child exit if {lit}`DONE\n` was not sent). -/
  steadyNs   : Nat
  /-- Monotonic nanoseconds from {lit}`DONE\n` until child exit ({lean}`0` when {lit}`DONE\n` was not sent). -/
  teardownNs : Nat
  /-- {lean}`true` when an explicit {lit}`DONE\n` line was received after {lit}`READY\n`. -/
  sawDone    : Bool
  deriving Repr, BEq, Inhabited

/-- Opt-in active telemetry configuration for one-shot process execution.
    Passive exit-time metrics ({lit}`wallNs`, {lit}`userNs`, {lit}`sysNs`, {lit}`peakMemBytes`,
    and POSIX {lit}`wait4` page-fault and context-switch counters) are always collected with zero
    periodic polling and zero pre-exec handshake overhead. Enable fields here only when active
    instrumentation is needed:
    * {lit}`hardwareCounters`: collect retired CPU {lit}`instructions` and {lit}`cycles`
      (macOS: {lit}`proc_pid_rusage` {lit}`RUSAGE_INFO_V6`/{lit}`V4` including Apple Silicon
      P-core counters; Linux: {lit}`perf_event_open(2)` with pre-exec sync handshake when
      permitted by the kernel/PMU).
    * {lit}`processGroupMemory`: periodically poll anonymous/physical memory across the child
      and its descendants while running (macOS: {lit}`proc_listpids(PROC_PGRP_ONLY)` +
      {lit}`ri_phys_footprint`; Linux: {lit}`/proc` tree walk + {lit}`Pss_Anon`/{lit}`RssAnon`)
      to populate {lit}`anonPeakMemBytes` and include descendants in {lit}`peakMemBytes`. -/
structure TelemetryConfig where
  /-- Collect CPU hardware performance counters ({lit}`instructions`, {lit}`cycles`, and Apple Silicon P-core counters). -/
  hardwareCounters   : Bool := false
  /-- Periodically poll process-group anonymous/physical memory across the child and its descendants. -/
  processGroupMemory : Bool := false
  deriving Repr, BEq, Inhabited

/-- No active instrumentation (default): passive {lit}`wait4` {lit}`rusage` and monotonic {lit}`wallNs` only. -/
def TelemetryConfig.none : TelemetryConfig := {}

/-- Enable all active telemetry ({name}`TelemetryConfig.hardwareCounters` and {name}`TelemetryConfig.processGroupMemory`). -/
def TelemetryConfig.all : TelemetryConfig :=
  { hardwareCounters := true, processGroupMemory := true }

/-- CPU, memory, OS {lit}`rusage`, and hardware counter telemetry collected for a process.
    * On POSIX platforms with {lit}`wait4(2)` (macOS, Linux, BSDs), {lit}`userNs`, {lit}`sysNs`,
      and {lit}`peakMemBytes` are always populated passively for the reaped child and its
      descendants (and are also populated for live processes on macOS by {lit}`pidUsage`), while
      {lit}`minorFaults`, {lit}`majorFaults`, {lit}`volCtxSwitches`, and {lit}`involCtxSwitches`
      report {lit}`struct rusage` counters for reaped children (and are {lean}`none` for
      {lit}`pidUsage` or {lit}`spawnFailed`).
    * Hardware counters ({lit}`instructions`, {lit}`cycles`, and Apple Silicon {lit}`pCore*`) are
      opt-in via {name}`TelemetryConfig.hardwareCounters` (macOS: {lit}`proc_pid_rusage`
      {lit}`RUSAGE_INFO_V6`/{lit}`V4` tracking the direct child task, where {lit}`pCoreCycles = some 0`
      on a heterogeneous host is distinct from {lean}`none`; Linux: {lit}`perf_event_open(2)`
      user-mode counters inherited across descendants and scaled when PMU-multiplexed).
    * Process-group memory polling ({lit}`anonPeakMemBytes`, also folded into {lit}`peakMemBytes`
      via {lit}`max`) is opt-in via {name}`TelemetryConfig.processGroupMemory`. -/
structure ResourceUsage where
  /-- User-mode CPU time in nanoseconds (including reaped descendants). -/
  userNs            : Nat := 0
  /-- Kernel/system-mode CPU time in nanoseconds (including reaped descendants). -/
  sysNs             : Nat := 0
  /-- Peak resident memory / physical footprint in bytes. -/
  peakMemBytes      : Nat := 0
  /-- Retired CPU instructions, when hardware counters are available. -/
  instructions      : Option Nat := none
  /-- Elapsed CPU cycles, when hardware counters are available. -/
  cycles            : Option Nat := none
  /-- Instructions retired on Apple Silicon Performance cores ({lit}`RUSAGE_INFO_V6`). -/
  pCoreInstructions : Option Nat := none
  /-- Cycles executed on Apple Silicon Performance cores ({lit}`RUSAGE_INFO_V6`). -/
  pCoreCycles       : Option Nat := none
  /-- Minor (soft / page-reclaim) page faults ({lit}`ru_minflt`, including reaped descendants). -/
  minorFaults       : Option Nat := none
  /-- Major (hard / I/O-backed) page faults ({lit}`ru_majflt`, including reaped descendants). -/
  majorFaults       : Option Nat := none
  /-- Voluntary context switches ({lit}`ru_nvcsw`, including reaped descendants). -/
  volCtxSwitches    : Option Nat := none
  /-- Involuntary context switches / preemptions ({lit}`ru_nivcsw`, including reaped descendants). -/
  involCtxSwitches  : Option Nat := none
  /-- Peak process-group anonymous/physical memory in bytes polled across the child and its
      descendants while running when {name}`TelemetryConfig.processGroupMemory` is enabled
      (macOS: {lit}`max(ri_lifetime_max_phys_footprint, sum(ri_phys_footprint))` over
      {lit}`PROC_PGRP_ONLY`; Linux: {lit}`sum(Pss_Anon)` across multi-process trees walked via
      {lit}`/proc/<p>/task/<tid>/children` with {lit}`/proc` {lit}`pgrp` fallback, or {lit}`RssAnon`
      for single-process runs, excluding clean file-backed page cache and avoiding CoW
      double-counting). Note that on Linux, very short-lived processes exiting before the initial
      {lit}`/proc` read can still report {name}`Option.none`, and {lit}`/proc/.../children` tracks
      direct descendant trees (so double-forked grandchildren reparented to PID 1 may be missed
      while descendants that called {lit}`setsid` are included). Always {name}`Option.none` unless
      {name}`TelemetryConfig.processGroupMemory` is enabled, or on spawn failure / unsupported
      platforms. -/
  anonPeakMemBytes  : Option Nat := none
  deriving Repr, BEq, Inhabited

/-- Total user + system CPU time in nanoseconds. -/
def ResourceUsage.cpuNs (u : ResourceUsage) : Nat :=
  u.userNs + u.sysNs

/-- Instructions per cycle scaled by 100 (e.g. {lean}`246` represents 2.46 IPC), when hardware counters are available. -/
def ResourceUsage.ipcX100 (u : ResourceUsage) : Option Nat :=
  match u.instructions, u.cycles with
  | some inst, some cyc => if inst > 0 && cyc > 0 then some ((inst * 100) / cyc) else none
  | _, _                => none

/-- Percentage of CPU cycles executed on Performance cores in basis points ({lit}`0..10000`),
    populated on heterogeneous Apple Silicon hosts via {lit}`RUSAGE_INFO_V6`. -/
def ResourceUsage.pCoreShareBps (u : ResourceUsage) : Option Nat :=
  match u.pCoreCycles, u.cycles with
  | some pCyc, some cyc => if cyc > 0 then some (min 10000 ((pCyc * 10000) / cyc)) else none
  | _, _                => none

/-- Algebraic termination status of a process, distinguishing signal termination ({lit}`SIGHUP = 1`)
    from spawn failure ({lit}`errno`) and normal exits ({lit}`0..255`). -/
inductive ExitStatus where
  /-- Normal process termination with POSIX exit status {name}`code` ({lit}`0..255`). -/
  | exited      (code : UInt8)
  /-- Process terminated by POSIX signal {name}`signal` (e.g. {lit}`9` for {lit}`SIGKILL`, {lit}`1` for {lit}`SIGHUP`). -/
  | signaled    (signal : UInt8)
  /-- Process failed to spawn with OS {name}`errno` (e.g. {lit}`ENOENT = 2`, {lit}`EINVAL = 22`). -/
  | spawnFailed (errno : Int)
  /-- Wait status could not be determined (also the fail-closed {name}`Inhabited.default`). -/
  | unknown
  deriving Repr, BEq

instance : Inhabited ExitStatus := ⟨.unknown⟩

/-- {lean}`true` iff the process exited normally with code {lit}`0`. -/
def ExitStatus.succeeded : ExitStatus → Bool
  | .exited 0 => true
  | _         => false

instance : ToString ExitStatus where
  toString
    | .exited c      => s!"exited({c})"
    | .signaled s    => s!"signaled({s})"
    | .spawnFailed e => s!"spawnFailed(errno={e})"
    | .unknown       => "unknown"

/-- Signed exit-code view: {lit}`>= 0` for normal exit, {lit}`-sig` for signal termination, {lit}`-1` for spawn/unknown error. -/
def ExitStatus.toInt : ExitStatus → Int
  | .exited c      => Int.ofNat c.toNat
  | .signaled s    => -(Int.ofNat s.toNat)
  | .spawnFailed _ => -1
  | .unknown       => -1

/-- Extract the normal exit code ({lit}`0..255`), or {name}`Option.none` if signaled, spawn-failed, or unknown. -/
def ExitStatus.exitCode? : ExitStatus → Option UInt8
  | .exited c => some c
  | _         => none

/-- Extract the terminating POSIX signal number, or {name}`Option.none` if not terminated by a signal. -/
def ExitStatus.signal? : ExitStatus → Option UInt8
  | .signaled s => some s
  | _           => none

/-- OS {lit}`errno` on {name}`ExitStatus.spawnFailed`, or {lit}`0` otherwise. -/
def ExitStatus.spawnErrno : ExitStatus → Int
  | .spawnFailed e => e
  | _              => 0

/-- Configuration options for one-shot process execution. -/
structure ExecOptions where
  /-- Optional working directory for the child ({name}`Option.none` inherits parent CWD). -/
  cwd          : Option System.FilePath := none
  /-- Environment variable policy for the child process. -/
  env          : EnvPolicy := .inherit #[]
  /-- Standard input configuration. -/
  stdin        : Stdin := .null
  /-- Standard output configuration. -/
  stdout       : StdoutTarget := .capture
  /-- Standard error configuration. -/
  stderr       : StderrTarget := .capture
  /-- Optional wall-clock timeout in milliseconds ({name}`Option.none` waits indefinitely; {lean}`some 0` triggers an immediate timeout). -/
  timeoutMs    : Option Nat := none
  /-- Timeout escalation grace window in milliseconds: {lean}`0` sends immediate {lit}`SIGKILL` to the process group;
      values above {lean}`0` send {lit}`SIGTERM` first, wait up to {lit}`killGraceMs`, then escalate to {lit}`SIGKILL`. -/
  killGraceMs  : Nat := 0
  /-- Optional phase-timing control pipe configuration on child fd 3. -/
  phaseTiming  : Option PhaseTimingConfig := none
  /-- macOS Apple Silicon only: opt-in to promoting parent QoS and launching via {lit}`/usr/sbin/taskpolicy -a --`.
      Caveat: because {lit}`/usr/sbin/taskpolicy` is SIP-protected, macOS {lit}`dyld` strips {lit}`DYLD_*`
      environment variables when {lit}`preferPCores := true`. -/
  preferPCores  : Bool := false
  /-- Optional minimum soft stack limit ({lit}`RLIMIT_STACK`) in bytes for the child process.
      Best-effort and raise-only: raises the child's soft limit up to {lit}`min(bytes, rlim_max)`
      without ever lowering below the inherited soft limit, and without mutating the parent
      process's {lit}`RLIMIT_STACK`. Applied before {lit}`execve`, so it works even for macOS
      executables linked with a custom {lit}`-Wl,-stack_size` (where in-process {lit}`setrlimit`
      fails with {lit}`EINVAL`). -/
  minStackBytes : Option Nat := none
  /-- Opt-in active telemetry (hardware performance counters and/or process-group memory polling).
      Defaults to {name}`TelemetryConfig.none` (passive {lit}`wait4` {lit}`rusage` and {lit}`wallNs`
      only, with zero periodic event-loop wakeups and zero {lit}`perf_event_open` overhead). -/
  telemetry     : TelemetryConfig := {}
  deriving Repr, BEq, Inhabited

/-- Command specification combining executable, arguments, and {name}`ExecOptions`.
    Supports both record syntax ({lit}`{ cmd := "git", args := #["status"], timeoutMs := some 5000 }`)
    and fluent {lit}`with*` / {lit}`arg` builder pipelines. -/
structure Command extends ExecOptions where
  /-- Executable name (resolved via {lit}`PATH` if it contains no {lit}`/`) or path. -/
  cmd  : String
  /-- Positional arguments passed as {lit}`argv[1..]`. -/
  args : Array String := #[]
  deriving Repr, BEq, Inhabited

/-- Create a {name}`Command` for executable {name}`cmd` with default {name}`ExecOptions`. -/
def Command.new (cmd : String) (args : Array String := #[]) : Command :=
  { cmd, args }

/-- Construct a {name}`Command` from a non-empty {name}`argv` array (returns {name}`Option.none` if empty). -/
def Command.ofArgv (argv : Array String) (opts : ExecOptions := {}) : Option Command :=
  match argv[0]? with
  | none     => none
  | some cmd => some { opts with cmd, args := argv.extract 1 argv.size }

/-- Flatten {name}`c` back into an {lit}`argv` array ({lit}`#[c.cmd] ++ c.args`). -/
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

/-- Set environment variable {name}`k` to {name}`v`, working cleanly on both {name}`EnvPolicy.inherit` and {name}`EnvPolicy.clear`. -/
def Command.setEnv (c : Command) (k v : String) : Command :=
  let env' := match c.env with
    | .inherit ovs => .inherit (ovs.push (k, some v))
    | .clear vars  => .clear (vars.push (k, v))
  { c with env := env' }

/-- Set multiple environment variables in order. -/
def Command.setEnvs (c : Command) (kvs : Array (String × String)) : Command :=
  kvs.foldl (fun acc (k, v) => acc.setEnv k v) c

/-- Unset environment variable {name}`k`, working cleanly on both {name}`EnvPolicy.inherit` and {name}`EnvPolicy.clear`. -/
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

/-- Request a best-effort minimum soft stack size ({lit}`RLIMIT_STACK`, in bytes) for the child process,
    clamped to {lit}`rlim_max` and never lowered below the inherited soft limit.
    See {name}`ExecOptions.minStackBytes`. -/
def Command.withMinStackBytes (c : Command) (bytes : Nat) : Command :=
  { c with minStackBytes := some bytes }

/-- Configure opt-in active telemetry (defaults to {name}`TelemetryConfig.all`).
    See {name}`TelemetryConfig`. -/
def Command.withTelemetry (c : Command) (cfg : TelemetryConfig := .all) : Command :=
  { c with telemetry := cfg }

/-- Opt in (or out) of CPU hardware counter collection ({lit}`instructions`, {lit}`cycles`, and Apple Silicon P-core counters). -/
def Command.withHardwareCounters (c : Command) (enable : Bool := true) : Command :=
  { c with telemetry := { c.telemetry with hardwareCounters := enable } }

/-- Opt in (or out) of periodic process-group anonymous/physical memory polling ({name}`ResourceUsage.anonPeakMemBytes`). -/
def Command.withProcessGroupMemory (c : Command) (enable : Bool := true) : Command :=
  { c with telemetry := { c.telemetry with processGroupMemory := enable } }

/-- Complete outcome of a one-shot process execution.
    Raw captured outputs are stored in {lit}`stdoutBytes` / {lit}`stderrBytes`; UTF-8 decoded views are
    available via {lit}`stdout`, {lit}`stderr`, {lit}`stdout?`, {lit}`stderr?`, {lit}`stdoutTrimmed`, and {lit}`stderrTrimmed`. -/
structure ExecResult where
  /-- Algebraic process termination status. -/
  status          : ExitStatus
  /-- {lean}`true` if the wall-clock timeout fired (even if the child exited cleanly during {name}`ExecOptions.killGraceMs`). -/
  timedOut        : Bool
  /-- Monotonic elapsed wall-clock time in nanoseconds. -/
  wallNs          : Nat
  /-- Optional monotonic startup/steady/teardown breakdown when {lit}`READY\n` was received on fd 3. -/
  phaseTiming     : Option PhaseTiming := none
  /-- CPU, memory, OS {lit}`rusage`, and hardware counter telemetry collected for the process. -/
  usage           : ResourceUsage := {}
  /-- {lean}`true` if captured stdout exceeded the configured {name}`StdoutTarget.capture` byte limit. -/
  stdoutTruncated : Bool
  /-- {lean}`true` if captured stderr exceeded the configured {name}`StderrTarget.capture` byte limit. -/
  stderrTruncated : Bool
  /-- Raw captured stdout bytes (empty unless {name}`StdoutTarget.capture` was used). -/
  stdoutBytes     : ByteArray
  /-- Raw captured stderr bytes (empty unless {name}`StderrTarget.capture` was used). -/
  stderrBytes     : ByteArray
  deriving Repr, BEq, Inhabited

/-- {lean}`true` iff the child exited with status {lit}`0` without timing out. -/
def ExecResult.succeeded (r : ExecResult) : Bool :=
  !r.timedOut && r.status == .exited 0

/-- Signed exit code view ({lit}`>= 0` for normal exit, {lit}`-sig` for signal termination, {lit}`-1` for spawn/unknown error).
    Prefer {name}`ExecResult.status` or {lit}`exitCode?` when distinguishing signals from spawn failures. -/
def ExecResult.exitCode (r : ExecResult) : Int :=
  r.status.toInt

/-- Normal exit code ({lit}`0..255`), or {name}`Option.none` if signaled, failed to spawn, or unknown. -/
def ExecResult.exitCode? (r : ExecResult) : Option UInt8 :=
  r.status.exitCode?

/-- Terminating POSIX signal number, or {name}`Option.none` if not signaled. -/
def ExecResult.signal? (r : ExecResult) : Option UInt8 :=
  r.status.signal?

/-- OS {lit}`errno` on spawn failure, or {lit}`0` otherwise. -/
def ExecResult.spawnErrno (r : ExecResult) : Int :=
  r.status.spawnErrno

/-- Lossy UTF-8 view of captured stdout bytes. -/
def ExecResult.stdout (r : ExecResult) : String :=
  String.fromUTF8Lossy r.stdoutBytes

/-- Lossy UTF-8 view of captured stderr bytes. -/
def ExecResult.stderr (r : ExecResult) : String :=
  String.fromUTF8Lossy r.stderrBytes

/-- Strict UTF-8 decoding of captured stdout bytes ({name}`Option.none` on invalid UTF-8). -/
def ExecResult.stdout? (r : ExecResult) : Option String :=
  String.fromUTF8? r.stdoutBytes

/-- Strict UTF-8 decoding of captured stderr bytes ({name}`Option.none` on invalid UTF-8). -/
def ExecResult.stderr? (r : ExecResult) : Option String :=
  String.fromUTF8? r.stderrBytes

/-- Lossy UTF-8 stdout with leading and trailing ASCII whitespace trimmed. -/
def ExecResult.stdoutTrimmed (r : ExecResult) : String :=
  r.stdout.trimAscii.copy

/-- Lossy UTF-8 stderr with leading and trailing ASCII whitespace trimmed. -/
def ExecResult.stderrTrimmed (r : ExecResult) : String :=
  r.stderr.trimAscii.copy

/-- Steady-state wall time when {lit}`READY\n` was observed on the phase-timing pipe, else full {name}`ExecResult.wallNs`. -/
def ExecResult.effectiveWallNs (r : ExecResult) : Nat :=
  (r.phaseTiming.map (·.steadyNs)).getD r.wallNs

/-- Total user + system CPU time in nanoseconds (delegates to {name}`ResourceUsage.cpuNs`). -/
def ExecResult.cpuNs (r : ExecResult) : Nat :=
  r.usage.cpuNs

/-- Peak resident memory / physical footprint in bytes (delegates to {name}`ResourceUsage.peakMemBytes`). -/
def ExecResult.peakMemBytes (r : ExecResult) : Nat :=
  r.usage.peakMemBytes

/-- Instructions per cycle scaled by 100 (delegates to {name}`ResourceUsage.ipcX100`). -/
def ExecResult.ipcX100 (r : ExecResult) : Option Nat :=
  r.usage.ipcX100

/-- Apple Silicon Performance-core cycle share in basis points (delegates to {name}`ResourceUsage.pCoreShareBps`). -/
def ExecResult.pCoreShareBps (r : ExecResult) : Option Nat :=
  r.usage.pCoreShareBps

/-- Concise diagnostic summary clipping stderr (and stdout fallback) for error reporting. -/
def ExecResult.errSummary (r : ExecResult) : String :=
  let clip (s : String) (cap : Nat) : String :=
    if s.length <= cap then s
    else "...\n" ++ (s.drop (s.length - cap)).copy
  let e := r.stderr.trimAscii.copy
  let o := r.stdout.trimAscii.copy
  let out :=
    if !e.isEmpty && !o.isEmpty then s!"{clip e 1000}\n[stdout]\n{clip o 1000}"
    else if !e.isEmpty then clip e 2000
    else clip o 2000
  let metaStr := s!"exit={r.exitCode}, errno={r.spawnErrno}, timedOut={r.timedOut}"
  if out.isEmpty then s!"({metaStr})" else s!"({metaStr}): {out}"

/-- Structured failure returned by checked execution ({lit}`Command.run`, {lit}`ExecResult.check`). -/
inductive ExecError where
  /-- Child could not be spawned (carries OS {name}`errno` and full {name}`result`). -/
  | spawnFailed (errno : Int) (result : ExecResult)
  /-- Child exceeded {name}`ExecOptions.timeoutMs` (carries full {name}`result`). -/
  | timedOut    (result : ExecResult)
  /-- Child terminated without timing out, but not with exit code {lean}`0`. -/
  | nonZeroExit (status : ExitStatus) (result : ExecResult)
  deriving Repr, BEq

/-- Extract the underlying {name}`ExecResult` carried by any {name}`ExecError`. -/
def ExecError.result : ExecError → ExecResult
  | .spawnFailed _ r => r
  | .timedOut r      => r
  | .nonZeroExit _ r => r

instance : ToString ExecError where
  toString
    | .spawnFailed _ r => s!"process spawn failed {r.errSummary}"
    | .timedOut r      => s!"process timed out {r.errSummary}"
    | .nonZeroExit _ r => s!"process failed {r.errSummary}"

/-- Verify that {name}`r` exited cleanly with status {lit}`0` without timing out, returning a structured {name}`ExecError` otherwise. -/
def ExecResult.check (r : ExecResult) : Except ExecError ExecResult :=
  match r.status with
  | .spawnFailed e => .error (.spawnFailed e r)
  | _ =>
    if r.timedOut then .error (.timedOut r)
    else if r.status == .exited 0 then .ok r
    else .error (.nonZeroExit r.status r)

end Process

end
