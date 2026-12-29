import Std.Sync.Channel
import Std.Sync.Mutex
import Std.Internal.UV.Timer
import Process.Types
import Process.Env
import Process.Exec

/-!
# Persistent Line-Framed Worker IPC ({lit}`Process.Worker`)

Session-isolated persistent worker processes with bounded line-framed stdout reading,
continuous tail stderr draining, wall-clock IPC timeouts, and single-flight idempotent
shutdown with process-group orphan cleanup.
-/
namespace Process.Worker

/-- Outcome of reading a single newline-delimited line from a persistent worker's stdout. -/
inductive ReadLine where
  /-- Complete decoded line (trailing {lit}`\r\n` or {lit}`\n` stripped). -/
  | line (text : String)
  /-- Worker stdout reached EOF or the handle has been closed. -/
  | eof
  /-- Read timeout expired before a full line became available. -/
  | timedOut
  /-- Incoming line exceeded {lit}`Options.maxLineBytes` (remainder of that line is discarded). -/
  | lineTooLong
  deriving Repr, BEq

instance : Inhabited ReadLine := ⟨.eof⟩

/-- Configuration options for spawning a persistent bidirectional worker process. -/
structure Options where
  /-- Optional working directory for the worker ({name}`Option.none` inherits parent CWD). -/
  cwd            : Option System.FilePath := none
  /-- Environment variable policy for the worker process. -/
  env            : EnvPolicy := .inherit #[]
  /-- Maximum raw bytes per stdout line before {lit}`\n` (including any trailing {lit}`\r`). -/
  maxLineBytes   : Nat := 4 * 1024 * 1024
  /-- Maximum trailing stderr bytes retained in memory while continuously draining stderr ({lean}`0` discards all stderr). -/
  maxStderrBytes : Nat := 64 * 1024
  /-- macOS Apple Silicon only: opt-in to promoting parent QoS and launching via {lit}`/usr/sbin/taskpolicy -a --`.
      Caveat: because {lit}`/usr/sbin/taskpolicy` is SIP-protected, macOS {lit}`dyld` strips {lit}`DYLD_*`
      environment variables when {lit}`preferPCores := true`. -/
  preferPCores   : Bool := false
  /-- Optional minimum soft stack limit ({lit}`RLIMIT_STACK`) in bytes for the worker process.
      Best-effort and raise-only: raises the worker's soft limit up to {lit}`min(bytes, rlim_max)`
      without ever lowering below the inherited soft limit, and without mutating the parent
      process's {lit}`RLIMIT_STACK`. Applied before {lit}`execve`, so it works even for macOS
      executables linked with a custom {lit}`-Wl,-stack_size` (where in-process {lit}`setrlimit`
      fails with {lit}`EINVAL`). -/
  minStackBytes  : Option Nat := none
  deriving Repr, BEq, Inhabited

/-- Outcome returned when closing a worker process.
    {lit}`status` is decoded directly from POSIX {lit}`waitpid(2)` ({lit}`WIFEXITED` / {lit}`WIFSIGNALED`),
    distinguishing explicit high exit codes ({lit}`129..255`) from signal termination.
    {lit}`rawExitCode` preserves the shell-style encoding ({lit}`0..255` on normal exit,
    {lit}`128 + sig` on signal termination). -/
structure CloseResult where
  /-- Decoded {name}`ExitStatus` from POSIX {lit}`waitpid(2)`. -/
  status      : ExitStatus
  /-- Shell-style exit code ({lit}`0..255` on normal exit, {lit}`128 + sig` on signal termination). -/
  rawExitCode : UInt32
  /-- Bounded trailing bytes captured from the worker's stderr. -/
  stderrBytes : ByteArray
  deriving Repr, BEq, Inhabited

/-- Signed exit-code view (delegates to {name}`ExitStatus.toInt`). -/
def CloseResult.exitCode (r : CloseResult) : Int :=
  r.status.toInt

/-- Lossy UTF-8 view of the captured trailing stderr bytes. -/
def CloseResult.stderr (r : CloseResult) : String :=
  String.fromUTF8Lossy r.stderrBytes

/-- {lean}`true` iff the worker exited normally with status {lit}`0`. -/
def CloseResult.succeeded (r : CloseResult) : Bool :=
  r.status == .exited 0

private def clampUInt64 (n : Nat) : UInt64 :=
  (min n (UInt64.size - 1)).toUInt64

private opaque WorkerProcPointed : NonemptyType
private def WorkerProc : Type := WorkerProcPointed.type

@[extern "lean_process_worker_spawn"]
private opaque workerSpawnRaw
    (argv : @& Array String)
    (cwd : @& String)
    (env : @& Array String)
    (envClear : UInt8)
    (preferPCores : UInt8)
    (minStackBytes : UInt64) : IO WorkerProc

@[extern "lean_process_worker_pid"]
private opaque workerPidRaw (proc : @& WorkerProc) : BaseIO UInt32

@[extern "lean_process_worker_write"]
private opaque workerWriteRaw (proc : @& WorkerProc) (data : @& ByteArray) (appendNl : UInt8) : BaseIO Bool

@[extern "lean_process_worker_read"]
private opaque workerReadRaw (proc : @& WorkerProc) (isStderr : UInt8) (maxBytes : UInt32) : BaseIO ByteArray

@[extern "lean_process_worker_close_fd"]
private opaque workerCloseFdRaw (proc : @& WorkerProc) (which : UInt8) : BaseIO Unit

@[extern "lean_process_worker_kill"]
private opaque workerKillRaw (proc : @& WorkerProc) (force : UInt8) : BaseIO Unit

@[extern "lean_process_worker_wait"]
private opaque workerWaitRaw (proc : @& WorkerProc) : BaseIO UInt64

private def decodeWaitPacked (packed : UInt64) : ExitStatus × UInt32 :=
  let kind := (packed >>> 32).toNat
  let val  := (packed &&& 0xffffffff).toNat
  if kind == 0 then (.exited (UInt8.ofNat val), val.toUInt32)
  else if kind == 1 then (.signaled (UInt8.ofNat val), (128 + val).toUInt32)
  else (.unknown, 0)

-- Wait for `t` to finish within `timeoutMs` using a one-shot libuv timer (used for short timeouts
-- and shutdown paths where we do not want to disturb or rely on the long-lived cached timer).
private def waitTaskOneShot (t : Task α) (timeoutMs : Option Nat) : BaseIO (Option α) := do
  match timeoutMs with
  | none => return some (← IO.wait t)
  | some 0 =>
    if ← IO.hasFinished t then return some t.get
    return none
  | some ms =>
    if ← IO.hasFinished t then
      return some t.get
    let timer ← match ← (Std.Internal.UV.Timer.mk (clampUInt64 ms) false).toBaseIO with
      | .ok tm   => pure tm
      | .error _ => return if ← IO.hasFinished t then some t.get else none
    let res ←
      try
        match ← timer.nextResult.toBaseIO with
        | .error _ => pure none
        | .ok p =>
          let tRes : Task (Option α) := t.map (sync := true) some
          let tTimeout : Task (Option α) := p.result?.map (sync := true) (fun _ => none)
          IO.waitAny [tRes, tTimeout]
      finally
        discard <| timer.stop.toBaseIO
    match res with
    | some a => return some a
    | none =>
      if ← IO.hasFinished t then return some t.get
      return none

-- Pre-mapped sentinel tasks attached ONCE per cached timer so repeated `IO.waitAny` calls never
-- allocate `Task.map` closures or grow `m_dependent_tasks` on long-lived workers.
private structure CachedTimer where
  timer            : Std.Internal.UV.Timer
  promise          : IO.Promise (Except IO.Error Unit)
  timeoutWriteTask : Task (Option Bool)
  timeoutReadTask  : Task (Option ReadLine)
  fireAtNs         : Nat

private inductive WritePayload where
  | bytes (data : ByteArray)
  | line  (text : String)

private structure InQueueState where
  queue  : Array (WritePayload × IO.Promise Bool) := #[]
  head   : Nat := 0
  closed : Bool := false

/-- Session-isolated POSIX worker process handle backed by the C99 shim ({lit}`setsid` /
    {lit}`POSIX_SPAWN_SETSID`), providing pre-exec {lit}`RLIMIT_STACK` boost ({name}`Options.minStackBytes`),
    optional Apple Silicon P-core QoS / {lit}`taskpolicy -a --`, process-group cleanup,
    continuous bounded tail stderr draining, and parent-enforced wall-clock IPC timeouts. -/
structure Handle where private mk ::
  private proc           : WorkerProc
  private closedRef      : IO.Ref Bool
  private writeBrokenRef : IO.Ref Bool
  private closePromiseMu : Std.Mutex (Option (IO.Promise CloseResult))
  private inMu           : Std.Mutex InQueueState
  private inCv           : Std.Condvar
  private outCh          : Std.CloseableChannel ReadLine
  private pendingRecvMu  : Std.Mutex (Option (Task (Option ReadLine)))
  private timerMu        : Std.Mutex (Option CachedTimer)
  private errTailMu      : Std.Mutex (ByteArray × ByteArray)
  private maxStderrBytes : Nat
  private inTask         : Task (Except IO.Error Unit)
  private outTask        : Task (Except IO.Error Unit)
  private errTask        : Task (Except IO.Error ByteArray)

private def closeInQueue (inMu : Std.Mutex InQueueState) (inCv : Std.Condvar) : BaseIO Unit := do
  let pending ← inMu.atomically do
    let st ← get
    let rem := st.queue.extract st.head st.queue.size
    set ({ queue := #[], head := 0, closed := true } : InQueueState)
    return rem
  inCv.notifyAll
  for (_, done) in pending do
    done.resolve false

private def Handle.stopCachedTimer (w : Handle) : BaseIO Unit := do
  let old? ← w.timerMu.atomically do
    let cur ← get
    set (none : Option CachedTimer)
    return cur
  if let some ct := old? then
    discard <| ct.timer.stop.toBaseIO

-- Obtain a cached timer firing at or before `deadlineNs`, creating/replacing it only when absent,
-- already fired, or firing after `deadlineNs`.
private def Handle.getCachedTimer (w : Handle) (deadlineNs remMs : Nat) : BaseIO (Option CachedTimer) := do
  let reused? ← w.timerMu.atomically do
    match ← get with
    | some ct =>
      if !(← IO.hasFinished ct.promise.result?) && ct.fireAtNs <= deadlineNs then
        return some ct
      else
        return none
    | none => return none
  if reused?.isSome then
    return reused?
  let tm ← match ← (Std.Internal.UV.Timer.mk (clampUInt64 remMs) false).toBaseIO with
    | .ok tm   => pure tm
    | .error _ => return none
  match ← tm.nextResult.toBaseIO with
  | .error _ =>
    discard <| tm.stop.toBaseIO
    return none
  | .ok p =>
    let nowArm ← IO.monoNanosNow
    let ct : CachedTimer := {
      timer            := tm
      promise          := p
      timeoutWriteTask := p.result?.map (sync := true) (fun _ => none)
      timeoutReadTask  := p.result?.map (sync := true) (fun _ => some .timedOut)
      fireAtNs         := nowArm + remMs * 1000000
    }
    let (stopped, old?) ← w.timerMu.atomically do
      let prev ← get
      if ← w.closedRef.get then
        return (true, some ct)
      set (some ct)
      return (false, prev)
    if let some old := old? then
      discard <| old.timer.stop.toBaseIO
    if stopped then return none
    return some ct

-- Tail-recursive deadline wait for write completion (`Task (Option Bool)`), zero `Task.map` per call.
private partial def Handle.waitWriteLoop (w : Handle) (t : Task (Option Bool))
    (deadlineNs remMs : Nat) : BaseIO (Option (Option Bool)) := do
  if ← IO.hasFinished t then
    return some t.get
  if remMs < 250 then
    return ← waitTaskOneShot t (some remMs)
  match ← w.getCachedTimer deadlineNs remMs with
  | none =>
    if ← IO.hasFinished t then return some t.get else return none
  | some ct =>
    match ← IO.waitAny [t, ct.timeoutWriteTask] with
    | some ok => return some (some ok)
    | none =>
      if ← IO.hasFinished t then
        return some t.get
      let now ← IO.monoNanosNow
      if now >= deadlineNs then
        return none
      let nextRem := max 1 ((deadlineNs - now + 999999) / 1000000)
      w.waitWriteLoop t deadlineNs nextRem

private def Handle.waitWrite (w : Handle) (t : Task (Option Bool)) (timeoutMs : Option Nat) :
    BaseIO (Option (Option Bool)) := do
  match timeoutMs with
  | none => return some (← IO.wait t)
  | some 0 =>
    if ← IO.hasFinished t then return some t.get else return none
  | some ms =>
    if ← IO.hasFinished t then return some t.get
    if ms < 250 then return ← waitTaskOneShot t (some ms)
    let now ← IO.monoNanosNow
    w.waitWriteLoop t (now + ms * 1000000) ms

-- Tail-recursive deadline wait for line receipt (`Task (Option ReadLine)`), zero `Task.map` per call.
private partial def Handle.waitReadLoop (w : Handle) (t : Task (Option ReadLine))
    (deadlineNs remMs : Nat) : BaseIO (Option (Option ReadLine)) := do
  if ← IO.hasFinished t then
    return some t.get
  if remMs < 250 then
    return ← waitTaskOneShot t (some remMs)
  match ← w.getCachedTimer deadlineNs remMs with
  | none =>
    if ← IO.hasFinished t then return some t.get else return none
  | some ct =>
    match ← IO.waitAny [t, ct.timeoutReadTask] with
    | some .timedOut =>
      if ← IO.hasFinished t then
        return some t.get
      let now ← IO.monoNanosNow
      if now >= deadlineNs then
        return none
      let nextRem := max 1 ((deadlineNs - now + 999999) / 1000000)
      w.waitReadLoop t deadlineNs nextRem
    | other => return some other

private def Handle.waitRead (w : Handle) (t : Task (Option ReadLine)) (timeoutMs : Option Nat) :
    BaseIO (Option (Option ReadLine)) := do
  match timeoutMs with
  | none => return some (← IO.wait t)
  | some 0 =>
    if ← IO.hasFinished t then return some t.get else return none
  | some ms =>
    if ← IO.hasFinished t then return some t.get
    if ms < 250 then return ← waitTaskOneShot t (some ms)
    let now ← IO.monoNanosNow
    w.waitReadLoop t (now + ms * 1000000) ms

private def trimTrailingCR (bs : ByteArray) : ByteArray := Id.run do
  let mut n := bs.size
  while n > 0 && bs.get! (n - 1) == 0x0d do
    n := n - 1
  if n == bs.size then bs else bs.extract 0 n

private def combineErrTail (maxBytes : Nat) (prev curr : ByteArray) : ByteArray :=
  if maxBytes == 0 then ByteArray.empty
  else
    let total := prev.size + curr.size
    if total == 0 then ByteArray.empty
    else if total <= maxBytes then
      if prev.isEmpty then curr
      else if curr.isEmpty then prev
      else
        let out := ByteArray.emptyWithCapacity total
        let out := prev.copySlice 0 out 0 prev.size false
        curr.copySlice 0 out prev.size curr.size false
    else if curr.size >= maxBytes then
      curr.extract (curr.size - maxBytes) curr.size
    else
      let needPrev := maxBytes - curr.size
      let prevStart := prev.size - needPrev
      let out := ByteArray.emptyWithCapacity maxBytes
      let out := prev.copySlice prevStart out 0 needPrev false
      curr.copySlice 0 out needPrev curr.size false

private def updateErrTail (maxBytes : Nat) (prev curr chunk : ByteArray) : ByteArray × ByteArray :=
  if maxBytes == 0 || chunk.isEmpty then (prev, curr)
  else if chunk.size >= maxBytes then
    (ByteArray.empty, chunk.extract (chunk.size - maxBytes) chunk.size)
  else
    let curr' := curr ++ chunk
    if curr'.size >= maxBytes then
      (curr', ByteArray.emptyWithCapacity maxBytes)
    else
      (prev, curr')

private def findByte (bs : ByteArray) (start : Nat) (target : UInt8) : Option Nat :=
  let rec go (i : Nat) : Option Nat :=
    if h : i < bs.size then
      if bs[i]'h == target then some i
      else go (i + 1)
    else none
  termination_by bs.size - i
  go start

private def appendSlice (dst src : ByteArray) (srcOff len : Nat) : ByteArray :=
  if len == 0 then dst
  else if dst.isEmpty then
    if srcOff == 0 && len == src.size then src else src.extract srcOff (srcOff + len)
  else
    src.copySlice srcOff dst dst.size len false

private partial def drainPipeDiscard (proc : WorkerProc) (isStderr : UInt8) : IO Unit := do
  let chunk ← workerReadRaw proc isStderr 4096
  if !chunk.isEmpty then
    drainPipeDiscard proc isStderr

private def sendOutItem (outCh : Std.CloseableChannel ReadLine) (item : ReadLine) : IO Bool := do
  if ← outCh.trySend item then
    return true
  match ← IO.wait (← outCh.send item) with
  | .ok ()   => return true
  | .error _ => return false

private partial def outReadLoop (proc : WorkerProc) (closedRef : IO.Ref Bool)
    (outCh : Std.CloseableChannel ReadLine) (maxLineBytes : Nat)
    (buf : ByteArray) (overCap : Bool) : IO Unit := do
  let chunk ← workerReadRaw proc 0 4096
  if chunk.isEmpty then
    if !(← closedRef.get) && !overCap && !buf.isEmpty then
      let lineBytes := trimTrailingCR buf
      let item := ReadLine.line (String.fromUTF8Lossy lineBytes)
      discard <| sendOutItem outCh item
    try outCh.close catch _ => pure ()
    return
  if ← closedRef.get then
    drainPipeDiscard proc 0
    return
  let n := chunk.size
  let mut pos : Nat := 0
  let mut curBuf := buf
  let mut curOver := overCap
  while pos < n do
    if curOver then
      match findByte chunk pos 0x0a with
      | some nl =>
        curOver := false
        pos := nl + 1
      | none =>
        pos := n
    else
      match findByte chunk pos 0x0a with
      | some nl =>
        if ← closedRef.get then
          drainPipeDiscard proc 0
          return
        let segLen := nl - pos
        if curBuf.size + segLen > maxLineBytes then
          curBuf := ByteArray.empty
          if !(← sendOutItem outCh .lineTooLong) then
            drainPipeDiscard proc 0
            return
        else
          let prevBuf := curBuf
          curBuf := ByteArray.empty
          let rawLine := appendSlice prevBuf chunk pos segLen
          let lineBytes := trimTrailingCR rawLine
          let item := ReadLine.line (String.fromUTF8Lossy lineBytes)
          if !(← sendOutItem outCh item) then
            drainPipeDiscard proc 0
            return
        pos := nl + 1
      | none =>
        let segLen := n - pos
        if curBuf.size + segLen > maxLineBytes then
          curBuf := ByteArray.empty
          curOver := true
          if !(← sendOutItem outCh .lineTooLong) then
            drainPipeDiscard proc 0
            return
        else
          let prevBuf := curBuf
          curBuf := ByteArray.empty
          curBuf := appendSlice prevBuf chunk pos segLen
        pos := n
  outReadLoop proc closedRef outCh maxLineBytes curBuf curOver

/-- Spawn a persistent session-isolated worker process with line-framed stdout and bounded tail stderr. -/
def spawn (argv : Array String) (opts : Options := {}) : IO (Except String Handle) := do
  if argv.isEmpty || argv[0]!.isEmpty then
    return .error "worker argv must be non-empty"
  for tok in argv do
    if tok.contains '\x00' then
      return .error "worker argv cannot contain NUL"
  let cwdStr ← match opts.cwd with
    | none   => pure ""
    | some d =>
      let ds := d.toString
      if ds.isEmpty then
        return .error "worker cwd cannot be empty"
      if ds.contains '\x00' then
        return .error "worker cwd cannot contain NUL"
      pure ds
  let (encodedEnv, isClear) ← match Process.Env.encodeForExec opts.env none with
    | .ok x    => pure x
    | .error e => return .error e
  let envClear : UInt8 := if isClear then 1 else 0
  let preferPCores : UInt8 := if opts.preferPCores then 1 else 0
  let minStackBytes : UInt64 := clampUInt64 (opts.minStackBytes.getD 0)
  let proc ← match ← (workerSpawnRaw argv cwdStr encodedEnv envClear preferPCores minStackBytes).toBaseIO with
    | .ok p    => pure p
    | .error e => return .error (toString e)
  let closedRef ← IO.mkRef false
  let writeBrokenRef ← IO.mkRef false
  let closePromiseMu ← Std.Mutex.new (none : Option (IO.Promise CloseResult))
  let inMu ← Std.Mutex.new ({} : InQueueState)
  let inCv ← Std.Condvar.new
  let outCh ← Std.CloseableChannel.new (some 16)
  let pendingRecvMu ← Std.Mutex.new (none : Option (Task (Option ReadLine)))
  let timerMu ← Std.Mutex.new (none : Option CachedTimer)
  let errTailMu ← Std.Mutex.new (ByteArray.empty, ByteArray.empty)
  let maxLineBytes := opts.maxLineBytes
  let maxStderrBytes := opts.maxStderrBytes

  let inTask ← IO.asTask (prio := .dedicated) do
    try
      while true do
        let next? ← inMu.atomically do
          inCv.waitUntil inMu.mutex do
            let st ← get
            return st.head < st.queue.size || st.closed
          let st ← get
          if hIdx : st.head < st.queue.size then
            let item := st.queue[st.head]
            let nextHead := st.head + 1
            if nextHead >= st.queue.size then
              set ({ st with queue := #[], head := 0 } : InQueueState)
            else if nextHead >= 16 then
              set ({ st with queue := st.queue.extract nextHead st.queue.size, head := 0 } : InQueueState)
            else
              set ({ st with head := nextHead } : InQueueState)
            return some item
          else
            return none
        match next? with
        | none => break
        | some (payload, done) =>
          let ok ←
            if ← writeBrokenRef.get then
              pure false
            else
              match payload with
              | .bytes bs =>
                if bs.isEmpty then pure true
                else workerWriteRaw proc bs 0
              | .line s =>
                workerWriteRaw proc s.toUTF8 1
          done.resolve ok
          if !ok then
            closeInQueue inMu inCv
            break
    finally
      workerCloseFdRaw proc 0

  let outTask ← IO.asTask (prio := .dedicated) do
    try
      -- Direct POSIX `read(fd, buf, 4096)` returns immediately as soon as any bytes arrive
      -- on the pipe (no 4 KiB libc `fread` buffering stall) while reading bulk frames efficiently.
      outReadLoop proc closedRef outCh maxLineBytes ByteArray.empty false
    finally
      workerCloseFdRaw proc 1

  let errTask ← IO.asTask (prio := .dedicated) do
    try
      if maxStderrBytes == 0 then
        drainPipeDiscard proc 1
        return ByteArray.empty
      while true do
        let chunk ← workerReadRaw proc 1 4096
        if chunk.isEmpty then
          break
        errTailMu.atomically do
          let (prev, curr) ← get
          set (ByteArray.empty, ByteArray.empty)
          set (updateErrTail maxStderrBytes prev curr chunk)
      errTailMu.atomically do
        let (prev, curr) ← get
        return combineErrTail maxStderrBytes prev curr
    finally
      workerCloseFdRaw proc 2

  return .ok {
    proc, closedRef, writeBrokenRef, closePromiseMu, inMu, inCv, outCh, pendingRecvMu,
    timerMu, errTailMu, maxStderrBytes, inTask, outTask, errTask
  }

/-- Live child PID ({lit}`0` once closed). -/
def Handle.pid (w : Handle) : BaseIO UInt32 := do
  if ← w.closedRef.get then return 0
  workerPidRaw w.proc

/-- Query live resource telemetry for this worker (empty {name}`ResourceUsage` once closed or on non-macOS). -/
def Handle.usage (w : Handle) : IO ResourceUsage := do
  let p ← w.pid
  if p == 0 then return {}
  Process.pidUsage p

private def Handle.writePayload (w : Handle) (payload : WritePayload) (timeoutMs : Option Nat) : IO Bool := do
  if (← w.closedRef.get) || (← w.writeBrokenRef.get) then return false
  if timeoutMs == some 0 then return false
  let done ← IO.Promise.new
  let queued ← w.inMu.atomically do
    let st ← get
    if st.closed then return false
    set ({ st with queue := st.queue.push (payload, done) } : InQueueState)
    return true
  if !queued then return false
  w.inCv.notifyOne
  match ← w.waitWrite done.result? timeoutMs with
  | some (some ok) => return ok
  | some none      => return false
  | none =>
    -- `inTask` is blocked on a full stdin pipe and cannot drop `stdinHandle` to signal EOF.
    w.writeBrokenRef.set true
    return false

/-- Write raw {name}`data` to the worker's stdin and flush, returning {lean}`false` on EOF/EPIPE/timeout/closed.
    Note: an empty {name}`ByteArray` is a no-op returning whether the worker write channel is still open
    and healthy. Passing {lean}`some 0` for {name}`timeoutMs` fails immediately ({lean}`false`) without enqueueing or
    poisoning the worker. A positive timeout that expires marks stdin broken so subsequent writes
    fail fast and {lit}`close` escalates immediately to {lit}`SIGKILL`. -/
def Handle.writeBytes (w : Handle) (data : ByteArray) (timeoutMs : Option Nat := some 30000) : IO Bool := do
  let inClosed ← w.inMu.atomically do return (← get).closed
  if (← w.closedRef.get) || (← w.writeBrokenRef.get) || inClosed then return false
  if data.isEmpty then return true
  w.writePayload (.bytes data) timeoutMs

/-- Write {name}`line` followed by {lit}`\n` to the worker's stdin and flush. -/
def Handle.writeLine (w : Handle) (line : String) (timeoutMs : Option Nat := some 30000) : IO Bool :=
  w.writePayload (.line line) timeoutMs

/-- Read one newline-delimited line from the worker's stdout ({name}`Option.none` waits indefinitely; {lean}`some 0` polls without blocking). -/
def Handle.readLine (w : Handle) (timeoutMs : Option Nat := some 300000) : IO ReadLine := do
  if ← w.closedRef.get then
    return .eof
  let pending? ← w.pendingRecvMu.atomically do
    let cur ← get
    set (none : Option (Task (Option ReadLine)))
    return cur
  match pending? with
  | some t =>
    match ← w.waitRead t timeoutMs with
    | some (some r) => return r
    | some none     => return .eof
    | none =>
      if !(← w.closedRef.get) then
        w.pendingRecvMu.atomically do set (some t)
      return .timedOut
  | none =>
    if let some r ← w.outCh.tryRecv then
      return r
    if ← w.outCh.isClosed then
      if let some r ← w.outCh.tryRecv then return r
      return .eof
    match timeoutMs with
    | some 0 =>
      if let some r ← w.outCh.tryRecv then return r
      if ← w.outCh.isClosed then return .eof
      return .timedOut
    | _ =>
      let t ← w.outCh.recv
      match ← w.waitRead t timeoutMs with
      | some (some r) => return r
      | some none     => return .eof
      | none =>
        if !(← w.closedRef.get) then
          w.pendingRecvMu.atomically do set (some t)
        return .timedOut

/-- Idempotent, single-flight worker shutdown and reap.
    Closes stdin (signaling EOF), optionally sends {lit}`SIGTERM` to the session when {name}`sendTerm` is {lean}`true`,
    waits up to {name}`graceMs` before escalating to {lit}`SIGKILL` ({lean}`0` kills immediately),
    sweeps any orphaned same-session grandchildren with {lit}`kill(-pid, SIGKILL)` while the worker is still
    a zombie before reaping, and returns the captured tail stderr. -/
def Handle.close (w : Handle) (graceMs : Nat := 2000) (sendTerm : Bool := false) : IO CloseResult := do
  let claim ← w.closePromiseMu.atomically do
    match ← get with
    | some existing => return Sum.inr existing
    | none =>
      let p ← IO.Promise.new
      set (some p)
      return Sum.inl p
  let closePromise : IO.Promise CloseResult ← match claim with
    | .inr existing =>
      return (← IO.wait existing.result?).getD { status := .unknown, rawExitCode := 0, stderrBytes := ByteArray.empty }
    | .inl p        => pure p
  w.closedRef.set true
  closeInQueue w.inMu w.inCv
  try w.outCh.close catch _ => pure ()
  w.pendingRecvMu.atomically do set (none : Option (Task (Option ReadLine)))
  w.stopCachedTimer
  let effectiveGraceMs := if ← w.writeBrokenRef.get then 0 else graceMs
  let packed ←
    if effectiveGraceMs == 0 then
      workerKillRaw w.proc 1
      workerWaitRaw w.proc
    else
      if sendTerm then
        workerKillRaw w.proc 0
      let waitTask ← BaseIO.asTask (prio := .dedicated) (workerWaitRaw w.proc)
      match ← waitTaskOneShot waitTask (some effectiveGraceMs) with
      | some p => pure p
      | none =>
        workerKillRaw w.proc 1
        IO.wait waitTask
  let (status, rawExitCode) := decodeWaitPacked packed
  let errBytes ← match ← waitTaskOneShot w.errTask (some 200) with
    | some (.ok bs) => pure bs
    | _ =>
      w.errTailMu.atomically do
        let (prev, curr) ← get
        return combineErrTail w.maxStderrBytes prev curr
  discard <| waitTaskOneShot w.outTask (some 200)
  discard <| waitTaskOneShot w.inTask (some 200)
  let res : CloseResult := { status, rawExitCode, stderrBytes := errBytes }
  closePromise.resolve res
  return res

/-- Immediately {lit}`SIGKILL` and reap the worker without waiting for {lit}`graceMs`. -/
def Handle.abort (w : Handle) : IO CloseResult :=
  w.close (graceMs := 0)

/-- Scoped RAII bracket around a worker handle, polymorphic over any monad supporting
    {name}`MonadFinally` and {name}`MonadLiftT` {name}`IO`.
    Calls {name}`Handle.close` with {name}`graceMs` and {name}`sendTerm` on normal return (idempotent if
    {name}`k` already called {name}`Handle.close` to inspect {name}`CloseResult`) and calls {name}`Handle.abort`
    on uncaught exception so unwinding never stalls waiting for a wedged worker. -/
def withWorker [Monad m] [MonadFinally m] [MonadLiftT IO m]
    (argv : Array String) (k : Handle → m α)
    (opts : Options := {}) (graceMs : Nat := 2000) (sendTerm : Bool := false) :
    m (Except String α) := do
  let w ← match ← (liftM (m := IO) (spawn argv opts)) with
    | .ok h    => pure h
    | .error e => return .error e
  let normalExitRef : IO.Ref Bool ← liftM (m := IO) (IO.mkRef false)
  try
    let res ← k w
    liftM (m := IO) (normalExitRef.set true)
    return .ok res
  finally
    let normal ← liftM (m := IO) normalExitRef.get
    if normal then
      discard <| liftM (m := IO) (w.close graceMs sendTerm)
    else
      discard <| liftM (m := IO) w.abort

end Process.Worker
