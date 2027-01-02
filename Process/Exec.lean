module

public import Process.Types
import Process.Env

/-!
# One-Shot Process Execution ({lit}`Process.Exec`)

Session-isolated POSIX process execution backed by the C99 shim ({lit}`c_shim/process_shim.c`),
along with live {lit}`proc_pid_rusage` / process-group memory telemetry and opt-in Apple Silicon P-core promotion.
-/
namespace Process

structure ExecWire where
  ints   : Array Int
  nats   : Array Nat
  stdout : ByteArray
  stderr : ByteArray

@[extern "lean_process_prepare_pcores"]
opaque preparePCores (promote : Bool) : IO Bool

/-- Return {lean}`true` on heterogeneous Apple Silicon hosts ({lit}`hw.nperflevels > 1`), without altering
    parent process QoS. Also ensures {lit}`SIGPIPE` is ignored process-wide. -/
public def hasHeterogeneousCores : IO Bool :=
  preparePCores false

/-- Promote the current process/thread to Apple Silicon Performance cores (no-op on non-macOS)
    and return whether the host has heterogeneous cores. -/
public def promoteToPCores : IO Bool :=
  preparePCores true

@[extern "lean_process_pid_rusage"]
opaque pidRusageRaw (pid : UInt32) : IO (Array Nat)

@[extern "lean_process_pgroup_anon_mem"]
opaque pgroupAnonMemRaw (pgid : UInt32) : IO Nat

/-- Query live process-group anonymous/physical memory in bytes for process group {name}`pgid`
    (macOS: summed {lit}`ri_phys_footprint` via {lit}`PROC_PGRP_ONLY`, falling back to direct PID
    lookup when no group members are listed; Linux: summed {lit}`Pss_Anon` across multi-process
    trees walked via {lit}`/proc/<p>/task/<tid>/children` with {lit}`/proc` {lit}`pgrp` fallback,
    or {lit}`RssAnon` for a single process; {lean}`0` on unsupported platforms or inaccessible PIDs). -/
public def pgroupAnonMemBytes (pgid : UInt32) : IO Nat :=
  pgroupAnonMemRaw pgid

/-- Query live resource usage telemetry for {name}`pid` (populated on macOS via {lit}`proc_pid_rusage`;
    returns empty zeros on non-macOS or inaccessible PIDs). -/
public def pidUsage (pid : UInt32) : IO ResourceUsage := do
  let a ← pidRusageRaw pid
  let inst := a[3]?.getD 0
  let cyc  := a[4]?.getD 0
  let hasPCore := a[7]?.getD 0 != 0
  return {
    userNs            := a[0]?.getD 0
    sysNs             := a[1]?.getD 0
    peakMemBytes      := a[2]?.getD 0
    instructions      := if inst > 0 then some inst else none
    cycles            := if cyc > 0 then some cyc else none
    pCoreInstructions := if hasPCore && inst > 0 then some (a[5]?.getD 0) else none
    pCoreCycles       := if hasPCore && cyc > 0 then some (a[6]?.getD 0) else none
  }

@[extern "lean_process_exec"]
opaque execRaw
    (argv : @& Array String)
    (paths : @& Array String)
    (env : @& Array String)
    (stdinBytes : @& ByteArray)
    (modes : @& ByteArray)
    (timeoutMs : UInt64)
    (killGraceMs : UInt64)
    (maxStdoutBytes : UInt64)
    (maxStderrBytes : UInt64)
    (minStackBytes : UInt64) : IO ExecWire

def einval : Int := 22

def clampUInt64 (n : Nat) : UInt64 :=
  (min n (UInt64.size - 1)).toUInt64

def mkInvalidResult (errno : Int) (detail : String := "") : ExecResult :=
  { status := .spawnFailed errno
    timedOut := false
    wallNs := 0
    phaseTiming := none
    usage := {}
    stdoutTruncated := false
    stderrTruncated := false
    stdoutBytes := ByteArray.empty
    stderrBytes := detail.toUTF8 }

def decodeWire (w : ExecWire) : ExecResult :=
  let gi (i : Nat) : Int := w.ints[i]?.getD 0
  let gn (i : Nat) : Nat := w.nats[i]?.getD 0
  let exitKind := gi 0
  let exitVal  := gi 1
  let status : ExitStatus :=
    if exitKind == 0 then .exited (UInt8.ofNat exitVal.toNat)
    else if exitKind == 1 then .signaled (UInt8.ofNat exitVal.toNat)
    else if exitKind == 2 then .spawnFailed exitVal
    else .unknown
  let sawReady  := gi 5 != 0
  let sawDone   := gi 6 != 0
  let hasPCore  := gi 7 != 0
  let hasRusage := gi 8 != 0
  let hasAnon   := gi 9 != 0
  let inst := gn 7
  let cyc  := gn 8
  let phaseTiming? : Option PhaseTiming :=
    if sawReady then
      some { startupNs := gn 4, steadyNs := gn 5, teardownNs := gn 6, sawDone }
    else none
  let usage : ResourceUsage := {
    userNs            := gn 1
    sysNs             := gn 2
    peakMemBytes      := gn 3
    instructions      := if inst > 0 then some inst else none
    cycles            := if cyc > 0 then some cyc else none
    pCoreInstructions := if hasPCore && inst > 0 then some (gn 9) else none
    pCoreCycles       := if hasPCore && cyc > 0 then some (gn 10) else none
    minorFaults       := if hasRusage then some (gn 11) else none
    majorFaults       := if hasRusage then some (gn 12) else none
    volCtxSwitches    := if hasRusage then some (gn 13) else none
    involCtxSwitches  := if hasRusage then some (gn 14) else none
    anonPeakMemBytes  := if hasAnon then some (gn 15) else none
  }
  {
    status
    timedOut        := gi 2 != 0
    wallNs          := gn 0
    phaseTiming     := phaseTiming?
    usage
    stdoutTruncated := gi 3 != 0
    stderrTruncated := gi 4 != 0
    stdoutBytes     := w.stdout
    stderrBytes     := w.stderr
  }

/-- Execute an argv array with full {name}`ExecOptions` (never throws on spawn error, timeout, or non-zero exit). -/
public def execArgv (argv : Array String) (opts : ExecOptions := {}) : IO ExecResult := do
  if argv.isEmpty then
    return mkInvalidResult einval "argv must be non-empty"
  let timingEnvVar? := opts.phaseTiming.map (·.envVar)
  let (encodedEnv, isClear) ← match Process.Env.encodeForExec opts.env timingEnvVar? with
    | .ok x    => pure x
    | .error e => return mkInvalidResult einval e
  let cwdStr ← match opts.cwd with
    | none   => pure ""
    | some p =>
      let s := p.toString
      if s.isEmpty then
        return mkInvalidResult einval "cwd cannot be empty"
      pure s
  let (stdinMode, stdinPath, stdinBytes) : UInt8 × String × ByteArray := match opts.stdin with
    | .null      => (0, "", ByteArray.empty)
    | .bytes bs  => (1, "", bs)
    | .file p    => (2, p.toString, ByteArray.empty)
    | .inherit   => (3, "", ByteArray.empty)
  let (stdoutMode, stdoutPath, maxStdout) : UInt8 × String × Nat := match opts.stdout with
    | .capture m      => (0, "", m)
    | .file p false   => (1, p.toString, 0)
    | .file p true    => (2, p.toString, 0)
    | .discard        => (3, "", 0)
    | .inherit        => (4, "", 0)
  let (stderrMode, stderrPath, maxStderr) : UInt8 × String × Nat := match opts.stderr with
    | .capture m      => (0, "", m)
    | .file p false   => (1, p.toString, 0)
    | .file p true    => (2, p.toString, 0)
    | .toStdout       => (3, "", 0)
    | .discard        => (4, "", 0)
    | .inherit        => (5, "", 0)
  let (hasTimeout, timeoutVal) : UInt8 × Nat := match opts.timeoutMs with
    | none    => (0, 0)
    | some ms => (1, ms)
  let hasTiming : UInt8 := if opts.phaseTiming.isSome then 1 else 0
  let preferPCores : UInt8 := if opts.preferPCores then 1 else 0
  let envClear : UInt8 := if isClear then 1 else 0
  let collectHwCounters : UInt8 := if opts.telemetry.hardwareCounters then 1 else 0
  let pollPgroupMem : UInt8 := if opts.telemetry.processGroupMemory then 1 else 0
  let modes := ByteArray.mk #[
    stdinMode, stdoutMode, stderrMode, envClear, hasTimeout, hasTiming, preferPCores,
    collectHwCounters, pollPgroupMem
  ]
  let paths := #[cwdStr, stdinPath, stdoutPath, stderrPath]
  let wire ← execRaw argv paths encodedEnv stdinBytes modes
    (clampUInt64 timeoutVal) (clampUInt64 opts.killGraceMs)
    (clampUInt64 maxStdout) (clampUInt64 maxStderr)
    (clampUInt64 (opts.minStackBytes.getD 0))
  return decodeWire wire

/-- Execute a {name}`Command` (never throws on spawn error, timeout, or non-zero exit). -/
public def Command.exec (c : Command) : IO ExecResult :=
  execArgv c.toArgv c.toExecOptions

/-- Execute a {name}`Command` and check that it exited with status {lean}`0` without timing out. -/
public def Command.run (c : Command) : IO (Except ExecError ExecResult) :=
  return (← c.exec).check

/-- Execute a {name}`Command` with inherited stdin/stdout/stderr and return its {name}`ExitStatus`
    (equivalent to Rust's {lit}`Command::status`). -/
public def Command.status (c : Command) : IO ExitStatus :=
  return (← c.withInheritStdio.exec).status

/-- Execute a {name}`Command` and return captured stdout as a {name}`String`, throwing {name}`IO.userError` on failure.
    Ensures stdout is captured if not already configured with {name}`StdoutTarget.capture`. -/
public def Command.output (c : Command) : IO String := do
  let c' := match c.stdout with
    | .capture _ => c
    | _          => c.withStdout .capture
  match ← c'.run with
  | .ok r    => return r.stdout
  | .error e => throw <| IO.userError (toString e)

/-- Execute a {name}`Command` and return captured stdout as raw {name}`ByteArray`, throwing {name}`IO.userError` on failure.
    Ensures stdout is captured if not already configured with {name}`StdoutTarget.capture`. -/
public def Command.outputBytes (c : Command) : IO ByteArray := do
  let c' := match c.stdout with
    | .capture _ => c
    | _          => c.withStdout .capture
  match ← c'.run with
  | .ok r    => return r.stdoutBytes
  | .error e => throw <| IO.userError (toString e)

/-- Top-level convenience: execute {name}`cmd` with {name}`args` and {name}`opts`, returning {name}`ExecResult`. -/
public def exec (cmd : String) (args : Array String := #[]) (opts : ExecOptions := {}) : IO ExecResult :=
  execArgv (#[cmd] ++ args) opts

/-- Top-level convenience: execute {name}`cmd` and check for clean exit {lean}`0`. -/
public def run (cmd : String) (args : Array String := #[]) (opts : ExecOptions := {}) :
    IO (Except ExecError ExecResult) :=
  return (← exec cmd args opts).check

/-- Top-level convenience: execute {name}`cmd` and return stdout as {name}`String`, throwing {name}`IO.Error` on failure. -/
public def output (cmd : String) (args : Array String := #[]) (opts : ExecOptions := {}) : IO String :=
  ({ opts with cmd, args } : Command).output

/-- Top-level convenience: execute {name}`cmd` and return stdout as raw {name}`ByteArray`, throwing {name}`IO.Error` on failure. -/
public def outputBytes (cmd : String) (args : Array String := #[]) (opts : ExecOptions := {}) : IO ByteArray :=
  ({ opts with cmd, args } : Command).outputBytes

/-- Top-level convenience: execute {name}`cmd` with inherited stdio and return its {name}`ExitStatus`. -/
public def status (cmd : String) (args : Array String := #[]) (opts : ExecOptions := {}) : IO ExitStatus :=
  ({ opts with cmd, args } : Command).status

end Process
